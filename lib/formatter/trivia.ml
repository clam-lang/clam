open Source

type comment = {
  text : string;
  starts_line : bool;
  ends_line : bool;
  after_blank_line : bool;
}

type around = {
  before : comment list;
  after : comment list;
  blank_line_before : bool;
  blank_line_after_comments : bool;
  previous : Token.t option;
}

(* By the offset that the token starts at. *)
type t = around Offset.Map.t
type lines = Same_line | Next_line | After_blank_line

(* How far apart two offsets are, with only white space between them. *)
let lines_between source start stop =
  let newlines =
    Span.text source (Span.make start stop)
    |> String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0
  in
  match newlines with 0 -> Same_line | 1 -> Next_line | _ -> After_blank_line

(* A comment without the white space at its end. A backslash there would join
   the next line to a line comment, so it keeps the white space after it, or
   gets a space if the file ends right after it. *)
let comment_text source span =
  let text = Span.text source span in
  let trimmed = String.trim text in
  if not (String.ends_with ~suffix:"\\" trimmed) then trimmed
  else if text = trimmed then text ^ " "
  else text

let is_new_line = function
  | Same_line -> false
  | Next_line | After_blank_line -> true

let is_blank_line = function
  | Same_line | Next_line -> false
  | After_blank_line -> true

(* A comment with the lines between it and what is before it. *)
type placed = { span : Span.t; distance : lines }

let place source ~start comments =
  let start, placed =
    comments
    |> List.fold ~init:(start, []) (fun (start, placed) (span : Span.t) ->
        let distance = lines_between source start span.start in
        (span.stop, { span; distance } :: placed))
  in
  (start, List.rev placed)

(* [last] is how far the token after the comments is from the last one. *)
let rec to_comments source ~last = function
  | [] -> []
  | { span; distance } :: rest ->
      let next =
        match rest with [] -> last | { distance; _ } :: _ -> distance
      in
      {
        text = comment_text source span;
        starts_line = is_new_line distance;
        ends_line = is_new_line next;
        after_blank_line = is_blank_line distance;
      }
      :: to_comments source ~last rest

let rec split_while f = function
  | x :: rest when f x ->
      let taken, left = split_while f rest in
      (x :: taken, left)
  | rest -> ([], rest)

(* The comments between two tokens: those that belong to the first, and those
   that belong to the second. *)
let split_comments ~previous comments =
  let on_line, further =
    split_while (fun comment -> not comment.starts_line) comments
  in
  match (previous, List.rev on_line) with
  | Some _, { ends_line = true; _ } :: _ -> (on_line, further)
  | (Some _ | None), _ -> ([], comments)

let set_after token after t =
  match (token : Token.t option) with
  | None -> t
  | Some token ->
      t
      |> Offset.Map.update token.span.start
           (Option.map (fun around -> { around with after }))

let make source ({ tokens; comments; diagnostics = _ } : Lexer.result) =
  let step (t, previous, comments) (token : Token.t) =
    let start =
      match previous with
      | None -> Offset.start_of_file
      | Some (previous : Token.t) -> previous.span.stop
    in
    let here, comments =
      split_while
        (fun (span : Span.t) -> Offset.compare span.start token.span.start < 0)
        comments
    in
    let stop, placed = place source ~start here in
    let last =
      match (token.kind, placed) with
      | Eof, _ :: _ -> Next_line
      | _ -> lines_between source stop token.span.start
    in
    let after, before =
      to_comments source ~last placed |> split_comments ~previous
    in
    let blank_line_before =
      match before with
      | first :: _ -> first.after_blank_line
      | [] -> is_blank_line last
    in
    let around =
      {
        before;
        after = [];
        blank_line_before;
        blank_line_after_comments = is_blank_line last;
        previous;
      }
    in
    let t =
      set_after previous after t |> Offset.Map.add token.span.start around
    in
    (t, Some token, comments)
  in
  let t, _, _ =
    List.fold ~init:(Offset.Map.empty, None, comments) step tokens
  in
  t

let around t (token : Token.t) = Offset.Map.find token.span.start t
