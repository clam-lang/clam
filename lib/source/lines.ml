type t = Offset.t array
type position = { line : int; column : int }

let of_text text =
  let start_after i c =
    if c = '\n' then Some (Offset.of_int (i + 1)) else None
  in
  String.to_seqi text
  |> Seq.filter_map (fun (i, c) -> start_after i c)
  |> Seq.cons Offset.start_of_file
  |> Array.of_seq

(* The last line that starts at or before the offset, by halving the range of
   lines that it can be. The line [low] always starts at or before the offset,
   and the line [high] after it. *)
let position starts offset =
  let rec find low high =
    if high - low <= 1 then low
    else
      let middle = (low + high) / 2 in
      if Offset.compare starts.(middle) offset <= 0 then find middle high
      else find low middle
  in
  let line = find 0 (Array.length starts) in
  {
    line = line + 1;
    column = Offset.length ~from:starts.(line) ~until:offset + 1;
  }

let start starts line =
  if line >= 1 && line <= Array.length starts then Some starts.(line - 1)
  else None
