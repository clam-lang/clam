(* The text, which every writer for it shares. The rest of a writer never changes:
   [within] and [indented] make another one. *)
type output = {
  buffer : Buffer.t;
  mutable next_line : int;
  mutable source_map : Source_map.t;
  mutable line_expected_by_cc : int option;
      (** the line of the module that the C compiler takes the next one for, if
          a directive has said so *)
}

type line_directives = { file : Path.t; lines : Source.Lines.t }

type t = {
  output : output;
  line_directives : line_directives option;
  depth : int;
  span : Source.Span.t option;
}

let create line_directives =
  let output =
    {
      buffer = Buffer.create 1024;
      next_line = 1;
      source_map = Source_map.empty;
      line_expected_by_cc = None;
    }
  in
  { output; line_directives; depth = 0; span = None }

let within t span = { t with span = Some span }
let indented t = { t with depth = t.depth + 1 }

let record output span =
  output.source_map <-
    Source_map.add ~line:output.next_line span output.source_map

let write_line output ~depth text =
  if String.contains text '\n' then failwith ("more than one line of C: " ^ text);
  if text <> "" then
    Buffer.add_string output.buffer (String.make (4 * depth) ' ');
  Buffer.add_string output.buffer text;
  Buffer.add_char output.buffer '\n';
  output.next_line <- output.next_line + 1;
  output.line_expected_by_cc <- Option.map succ output.line_expected_by_cc

(* Only where the C compiler would count to another line by itself. The first one
   names the file too, and those after it are still about that file. *)
let write_line_directive_if_needed output { file; lines } (span : Source.Span.t)
    =
  let { Source.Lines.line; _ } = Source.Lines.position lines span.start in
  let write_directive directive =
    write_line output ~depth:0 directive;
    output.line_expected_by_cc <- Some line
  in
  match output.line_expected_by_cc with
  | Some expected when Int.equal expected line -> ()
  | Some _ -> write_directive (Format.asprintf "#line %d" line)
  | None ->
      Path.to_string file
      |> Format.asprintf "#line %d %a" line C_print.pp_string
      |> write_directive

let write_line_directive { output; line_directives; _ } span =
  Option.iter
    (fun line_directives ->
      write_line_directive_if_needed output line_directives span)
    line_directives

(* The directive comes first, as it is a line of the C itself: [record] then has
   the number of the line that is written after it. *)
let line t format =
  let write text =
    Option.iter (write_line_directive t) t.span;
    Option.iter (record t.output) t.span;
    write_line t.output ~depth:t.depth text
  in
  Format.kasprintf write format

let next_line t = t.output.next_line
let text t = Buffer.contents t.output.buffer
let source_map t = t.output.source_map
