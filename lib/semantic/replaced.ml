(* One name that was replaced, in the two texts. *)
type replacement = { old_span : Source.Span.t; new_span : Source.Span.t }
type t = { text : string; replacements : replacement iarray }

let make ~text ~spans ~by =
  let buffer = Buffer.create (String.length text) in
  let copy ~from ~until =
    Buffer.add_substring buffer text from (until - from)
  in
  let replace (copied, replacements) (old_span : Source.Span.t) =
    copy ~from:copied ~until:(Source.Offset.to_int old_span.start);
    let start = Source.Offset.of_int (Buffer.length buffer) in
    Buffer.add_string buffer by;
    let stop = Source.Offset.of_int (Buffer.length buffer) in
    ( Source.Offset.to_int old_span.stop,
      { old_span; new_span = Source.Span.make start stop } :: replacements )
  in
  let copied, replacements = List.fold_left replace (0, []) spans in
  copy ~from:copied ~until:(String.length text);
  {
    text = Buffer.contents buffer;
    replacements = Iarray.of_list (List.rev replacements);
  }

let text { text; _ } = text

(* The last replacement whose span, as [span_of] gives it, starts at [offset]
   or before, by a binary search. *)
let last_starting_by { replacements; _ } span_of offset =
  let rec search ~low ~high =
    if low >= high then low
    else
      let middle = (low + high) / 2 in
      let ({ start; _ } : Source.Span.t) =
        span_of (Iarray.get replacements middle)
      in
      if Source.Offset.compare start offset <= 0 then
        search ~low:(middle + 1) ~high
      else search ~low ~high:middle
  in
  match search ~low:0 ~high:(Iarray.length replacements) with
  | 0 -> None
  | after -> Some (Iarray.get replacements (after - 1))

let is_replaced t offset =
  last_starting_by t (fun { old_span; _ } -> old_span) offset
  |> Option.exists (fun { old_span; _ } ->
      Source.Offset.equal old_span.start offset)

let before t offset =
  match last_starting_by t (fun { new_span; _ } -> new_span) offset with
  | None -> offset
  | Some { old_span; new_span } ->
      if Source.Span.contains new_span offset then old_span.start
      else
        Source.Offset.add old_span.stop
          (Source.Offset.length ~from:new_span.stop ~until:offset)
