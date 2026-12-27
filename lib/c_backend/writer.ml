type output = {
  buffer : Buffer.t;
  mutable next_line : int;
  mutable source_map : Source_map.t;
}

type t = { output : output; depth : int; span : Source.Span.t option }

let create () =
  let output =
    {
      buffer = Buffer.create 1024;
      next_line = 1;
      source_map = Source_map.empty;
    }
  in
  { output; depth = 0; span = None }

let within t span = { t with span = Some span }
let indented t = { t with depth = t.depth + 1 }

let record output span =
  output.source_map <-
    Source_map.add ~line:output.next_line span output.source_map

let write_line { output; depth; span } text =
  if String.contains text '\n' then failwith ("more than one line of C: " ^ text);
  if text <> "" then
    Buffer.add_string output.buffer (String.make (4 * depth) ' ');
  Buffer.add_string output.buffer text;
  Buffer.add_char output.buffer '\n';
  Option.iter (record output) span;
  output.next_line <- output.next_line + 1

let line t format = Format.kasprintf (write_line t) format
let next_line t = t.output.next_line
let text t = Buffer.contents t.output.buffer
let source_map t = t.output.source_map
