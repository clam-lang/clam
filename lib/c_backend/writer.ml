type output = { buffer : Buffer.t; mutable next_line : int }
type t = { output : output; depth : int }

let create () =
  { output = { buffer = Buffer.create 1024; next_line = 1 }; depth = 0 }

let indented t = { t with depth = t.depth + 1 }

let write_line { output; depth } text =
  if String.contains text '\n' then failwith ("more than one line of C: " ^ text);
  if text <> "" then
    Buffer.add_string output.buffer (String.make (4 * depth) ' ');
  Buffer.add_string output.buffer text;
  Buffer.add_char output.buffer '\n';
  output.next_line <- output.next_line + 1

let line t format = Format.kasprintf (write_line t) format
let next_line t = t.output.next_line
let text t = Buffer.contents t.output.buffer
