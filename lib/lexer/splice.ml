open Source

(* [origin.(i)] is where [text.[i]] is in the source; a last entry holds the
   source's length. [None] when the source has no splice. *)
type t = { text : string; origin : int array option }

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

let span t (sp : Span.t) =
  match t.origin with
  | None -> sp
  | Some origin ->
      let start = origin.(sp.start) in
      let stop =
        if sp.stop > sp.start then origin.(sp.stop - 1) + 1 else start
      in
      Span.make start stop
