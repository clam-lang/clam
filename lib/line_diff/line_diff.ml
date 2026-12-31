type hunk = { replaced : Source.Span.t; replacement : string }

(* The offsets where the lines of [text] start, and then the end of [text]:
   ["a\nb"] has [[| 0; 2; 3 |]], and [""] has [[| 0 |]]. *)
let line_starts text =
  let length = String.length text in
  let starts = ref [ 0 ] in
  String.iteri
    (fun i char ->
      if Char.equal char '\n' && i + 1 < length then
        starts := (i + 1) :: !starts)
    text;
  if length > 0 then starts := length :: !starts;
  Array.of_list (List.rev !starts)

type lines = { text : string; starts : int array; ids : int array }

(* [ids.(i)] stands for the bytes of line [i], so that two lines are compared
   as two integers. Both texts take their ids from one [table]. *)
let lines table text =
  let starts = line_starts text in
  let id i =
    let line = String.slice ~start:starts.(i) ~stop:starts.(i + 1) text in
    match Hashtbl.find_opt table line with
    | Some id -> id
    | None ->
        let id = Hashtbl.length table in
        Hashtbl.add table line id;
        id
  in
  { text; starts; ids = Array.init (Array.length starts - 1) id }

let count lines = Array.length lines.ids

(* The lines [first, last) of [from] that [into] replaces with its lines
   [first', last'). *)
type gap = { first : int; last : int; first' : int; last' : int }

let hunk_of_gap from into { first; last; first'; last' } =
  {
    replaced =
      Source.Span.make
        (Source.Offset.of_int from.starts.(first))
        (Source.Offset.of_int from.starts.(last));
    replacement =
      String.slice ~start:into.starts.(first') ~stop:into.starts.(last')
        into.text;
  }

(* Myers' algorithm, on the lines [low, high) of [from] and [low', high') of
   [into]. [x] counts the lines of [from] that are passed, [y] those of
   [into], and a diagonal [k] is where [x - y = k]. After [d] lines are removed
   or added, [furthest.(k)] is the largest [x] that is reached on [k], going
   down a diagonal for as long as the lines are the same:

   {v
         into: a  c
   from: a       \       x 0 -> 1 on the diagonal, as both are `a`
         b        |      then a line of [from] is removed
         c         \     and `c` is passed on the diagonal
   v}

   Each step [d] is kept, to walk back from the end to the start and see the
   lines that are the same. It is [Some] of those, as pairs of lines in order,
   or [None] if more than [max_distance] steps are needed. *)
let same_lines ~max_distance from into ~low ~high ~low' ~high' =
  let n = high - low and m = high' - low' in
  let bound = Int.min max_distance (n + m) in
  let index k = k + bound + 1 in
  let goes_down furthest d k =
    k = -d || (k <> d && furthest.(index (k - 1)) < furthest.(index (k + 1)))
  in
  let rec slide x y =
    if x < n && y < m && from.ids.(low + x) = into.ids.(low' + y) then
      slide (x + 1) (y + 1)
    else x
  in
  let furthest = Array.make ((2 * bound) + 3) 0 in
  let before = ref [] in
  let rec step d =
    if d > bound then None
    else (
      before := Array.copy furthest :: !before;
      let rec diagonal k =
        if k > d then step (d + 1)
        else
          let x =
            if goes_down furthest d k then furthest.(index (k + 1))
            else furthest.(index (k - 1)) + 1
          in
          let x = slide x (x - k) in
          furthest.(index k) <- x;
          if x >= n && x - k >= m then Some d else diagonal (k + 2)
      in
      diagonal (-d))
  in
  let rec diagonal x y ~stop same =
    if x > stop then
      diagonal (x - 1) (y - 1) ~stop ((low + x - 1, low' + y - 1) :: same)
    else same
  in
  (* [before.(d)] is [furthest] as step [d] found it. *)
  let rec walk_back before d x y same =
    if d = 0 then diagonal x y ~stop:0 same
    else
      let k = x - y in
      let down = goes_down before.(d) d k in
      let k' = if down then k + 1 else k - 1 in
      let x' = before.(d).(index k') in
      let stop = if down then x' else x' + 1 in
      walk_back before (d - 1) x' (x' - k') (diagonal x y ~stop same)
  in
  match step 0 with
  | None -> None
  | Some d -> Some (walk_back (Array.of_list (List.rev !before)) d n m [])

(* The gaps between the lines in [same], which are pairs of lines in order. *)
let gaps ~low ~high ~low' ~high' same =
  let gap first last first' last' acc =
    if first < last || first' < last' then { first; last; first'; last' } :: acc
    else acc
  in
  let rec go first first' same acc =
    match same with
    | [] -> List.rev (gap first high first' high' acc)
    | (x, y) :: rest -> go (x + 1) (y + 1) rest (gap first x first' y acc)
  in
  go low low' same []

let rec common_prefix from into i =
  if i < count from && i < count into && from.ids.(i) = into.ids.(i) then
    common_prefix from into (i + 1)
  else i

let rec common_suffix from into ~prefix i =
  let x = count from - 1 - i and y = count into - 1 - i in
  if x >= prefix && y >= prefix && from.ids.(x) = into.ids.(y) then
    common_suffix from into ~prefix (i + 1)
  else i

let hunks ~max_distance ~from ~into =
  let table = Hashtbl.create 1024 in
  let from = lines table from and into = lines table into in
  let low = common_prefix from into 0 in
  let suffix = common_suffix from into ~prefix:low 0 in
  let high = count from - suffix and high' = count into - suffix in
  let gaps =
    if low = high && low = high' then []
    else
      match same_lines ~max_distance from into ~low ~high ~low':low ~high' with
      | Some same -> gaps ~low ~high ~low':low ~high' same
      | None -> [ { first = low; last = high; first' = low; last' = high' } ]
  in
  List.map (hunk_of_gap from into) gaps
