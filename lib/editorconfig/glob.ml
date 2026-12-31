type element =
  | Character of char
  | Any_character  (** [?] *)
  | Any_in_component  (** [*] *)
  | Any_text  (** [**] *)
  | Directories  (** [**/], none or more components that each end in [/] *)
  | Class of { members : bool array }  (** [[ab]], by character code *)
  | Choice of element list list  (** [{a,b}] *)
  | Number of { low : int; high : int }  (** [{1..12}] *)

type t = element list

(* [find_closing_brace name i] is the index of the [}] that closes the [{] at
   [i], with other braces nested between them, and skipping what a backslash
   escapes. *)
let find_closing_brace name i =
  let n = String.length name in
  let rec go j depth =
    if j >= n then None
    else
      match name.[j] with
      | '\\' -> go (j + 2) depth
      | '}' -> if depth = 0 then Some j else go (j + 1) (depth - 1)
      | '{' -> go (j + 1) (depth + 1)
      | _ -> go (j + 1) depth
  in
  go (i + 1) 0

(* [find_closing_bracket name i] is the index of the first [\]] after the [\[]
   at [i] that no backslash escapes. A [\[] between them stands for itself. *)
let find_closing_bracket name i =
  let n = String.length name in
  let rec go j =
    if j >= n then None
    else
      match name.[j] with '\\' -> go (j + 2) | ']' -> Some j | _ -> go (j + 1)
  in
  go (i + 1)

(* [split_choices text] cuts [text] at each comma that is not inside a nested
   brace and not escaped. *)
let split_choices text =
  let n = String.length text in
  let rec go start j depth choices =
    if j >= n then List.rev (String.slice ~start ~stop:n text :: choices)
    else
      match text.[j] with
      | '\\' -> go start (j + 2) depth choices
      | '{' -> go start (j + 1) (depth + 1) choices
      | '}' -> go start (j + 1) (depth - 1) choices
      | ',' when depth = 0 ->
          go (j + 1) (j + 1) depth (String.slice ~start ~stop:j text :: choices)
      | _ -> go start (j + 1) depth choices
  in
  go 0 0 0 []

let is_digit c = '0' <= c && c <= '9'

(* At most 9 digits, so that no sum of them overflows. *)
let signed_number text =
  let digits =
    if String.starts_with ~prefix:"-" text then String.drop 1 text else text
  in
  if digits <> "" && String.length digits <= 9 && String.for_all is_digit digits
  then Some (int_of_string text)
  else None

let number_range text =
  let rec find_dots i =
    if i + 1 >= String.length text then None
    else if text.[i] = '.' && text.[i + 1] = '.' then Some i
    else find_dots (i + 1)
  in
  match find_dots 0 with
  | None -> None
  | Some i -> (
      match
        ( signed_number (String.take i text),
          signed_number (String.drop (i + 2) text) )
      with
      | Some low, Some high when low <= high -> Some (Number { low; high })
      | Some _, Some _ | None, _ | _, None -> None)

(* [class_members text] is the set of the characters between the brackets of
   [\[text\]], where [a-c] is a range and a backslash escapes the character
   after it. A negated class never matches [/]. *)
let class_members text =
  let negated, text =
    if String.starts_with ~prefix:"!" text then (true, String.drop 1 text)
    else (false, text)
  in
  let members = Array.make 256 false in
  let n = String.length text in
  let rec go i =
    if i < n then
      let c, i =
        if text.[i] = '\\' && i + 1 < n then (text.[i + 1], i + 2)
        else (text.[i], i + 1)
      in
      if i + 1 < n && text.[i] = '-' then begin
        for code = Char.code c to Char.code text.[i + 1] do
          members.(code) <- true
        done;
        go (i + 2)
      end
      else begin
        members.(Char.code c) <- true;
        go i
      end
  in
  go 0;
  if negated then begin
    Array.iteri (fun code member -> members.(code) <- not member) members;
    members.(Char.code '/') <- false
  end;
  members

let rec parse name =
  let n = String.length name in
  let rec go i elements =
    if i >= n then List.rev elements
    else
      match name.[i] with
      | '\\' when i + 1 < n -> go (i + 2) (Character name.[i + 1] :: elements)
      | '?' -> go (i + 1) (Any_character :: elements)
      | '*' when i + 1 < n && name.[i + 1] = '*' ->
          if i + 2 < n && name.[i + 2] = '/' then
            go (i + 3) (Directories :: elements)
          else go (i + 2) (Any_text :: elements)
      | '*' -> go (i + 1) (Any_in_component :: elements)
      | '[' -> bracket i elements
      | '{' -> brace i elements
      | c -> go (i + 1) (Character c :: elements)
  and bracket i elements =
    match find_closing_bracket name i with
    | None -> go (i + 1) (Character '[' :: elements)
    | Some j ->
        let members =
          class_members (String.slice ~start:(i + 1) ~stop:j name)
        in
        go (j + 1) (Class { members } :: elements)
  and brace i elements =
    match find_closing_brace name i with
    | None -> go (i + 1) (Character '{' :: elements)
    | Some j -> (
        let inside = String.slice ~start:(i + 1) ~stop:j name in
        let literal () =
          String.fold_left
            (fun elements c -> Character c :: elements)
            elements
            (String.slice ~start:i ~stop:(j + 1) name)
        in
        match split_choices inside with
        | [ _ ] -> (
            match number_range inside with
            | Some number -> go (j + 1) (number :: elements)
            | None -> go (j + 1) (literal ()))
        | choices -> go (j + 1) (Choice (List.map parse choices) :: elements))
  in
  go 0 []

let rec has_separator elements =
  List.exists
    (function
      | Character '/' | Directories -> true
      | Choice choices -> List.exists has_separator choices
      | Character _ | Any_character | Any_in_component | Any_text | Class _
      | Number _ ->
          false)
    elements

let of_section_name name =
  match parse name with
  | Character '/' :: rest -> rest
  | elements when has_separator elements -> elements
  | elements -> Directories :: elements

(* The matching follows every way at once, as a set of the positions in the
   path that the elements so far can end at: [active.(i)] is whether they can
   match the first [i] characters. Each element makes the next set in one pass
   over the path, so no element is tried again for each way to get to it. *)
let rec step path active element =
  let n = String.length path in
  let next = Array.make (n + 1) false in
  let each_character matches =
    for i = 0 to n - 1 do
      if active.(i) && matches path.[i] then next.(i + 1) <- true
    done
  in
  (match element with
  | Character c -> each_character (Char.equal c)
  | Any_character -> each_character (fun c -> c <> '/')
  | Class { members } -> each_character (fun c -> members.(Char.code c))
  | Any_in_component ->
      let reached = ref false in
      for i = 0 to n do
        if active.(i) then reached := true;
        if !reached then next.(i) <- true;
        if i < n && path.[i] = '/' then reached := false
      done
  | Any_text ->
      let reached = ref false in
      for i = 0 to n do
        if active.(i) then reached := true;
        if !reached then next.(i) <- true
      done
  | Directories ->
      let reached = ref false in
      for i = 0 to n do
        if active.(i) then begin
          reached := true;
          next.(i) <- true
        end;
        if i < n && path.[i] = '/' && !reached then next.(i + 1) <- true
      done
  | Choice choices ->
      List.iter
        (fun choice ->
          Array.iteri
            (fun i reached -> if reached then next.(i) <- true)
            (run path active choice))
        choices
  | Number { low; high } ->
      for i = 0 to n do
        if active.(i) then number_ends path i ~low ~high next
      done);
  next

and run path active elements = List.fold ~init:active (step path) elements

(* [number_ends path i ~low ~high next] marks in [next] the end of each number
   that starts at [i] and is from [low] to [high]. The digits stop counting
   once the number is past both ends, so a long run of them costs no more. *)
and number_ends path i ~low ~high next =
  let n = String.length path in
  let sign, start = if i < n && path.[i] = '-' then (-1, i + 1) else (1, i) in
  let bound = max (abs low) (abs high) in
  let rec digits j value =
    if j < n && is_digit path.[j] then
      let value = (value * 10) + (Char.code path.[j] - Char.code '0') in
      if value <= bound then begin
        let number = sign * value in
        if low <= number && number <= high then next.(j + 1) <- true;
        digits (j + 1) value
      end
  in
  digits start 0

let matches glob path =
  let path = Path.to_string path in
  let n = String.length path in
  let start = Array.make (n + 1) false in
  start.(0) <- true;
  (run path start glob).(n)
