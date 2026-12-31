open Source

(* [origin.(i)] is where [text.[i]] is in the source; a last entry holds the
   source's length. Where `ab` is split into `a`, a backslash, a newline and
   `b`:

     text      a  b
     index     0  1  2
     origin    0  3  4

   [None] when the source has no backslash, and so no splice. *)
type t = { text : string; origin : int array option }

(* The number of bytes of the splice at [i], if there is one. *)
let splice_length src i =
  let at j c = j < String.length src && src.[j] = c in
  if not (at i '\\') then None
  else if at (i + 1) '\n' then Some 2
  else if at (i + 1) '\r' && at (i + 2) '\n' then Some 3
  else None

let remove src =
  if not (String.contains src '\\') then { text = src; origin = None }
  else
    let n = String.length src in
    let buf = Buffer.create n and origin = Dynarray.create () in
    let rec copy i =
      if i < n then
        match splice_length src i with
        | Some length -> copy (i + length)
        | None ->
            Buffer.add_char buf src.[i];
            Dynarray.add_last origin i;
            copy (i + 1)
    in
    copy 0;
    Dynarray.add_last origin n;
    { text = Buffer.contents buf; origin = Some (Dynarray.to_array origin) }

let text t = t.text

(* The end of a span is one after its last character, and not where the next one
   is: a splice between the two would be in the span otherwise. *)
let span t (sp : Span.t) =
  match t.origin with
  | None -> sp
  | Some origin ->
      let start = origin.(Offset.to_int sp.start) in
      let stop =
        if Offset.length ~from:sp.start ~until:sp.stop > 0 then
          origin.(Offset.to_int sp.stop - 1) + 1
        else start
      in
      Span.make (Offset.of_int start) (Offset.of_int stop)
