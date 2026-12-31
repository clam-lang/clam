(* The text, which every writer for it shares. The rest of a writer never changes:
   [within] and [indented] make another one. *)
type output = {
  buffer : Buffer.t;
  mutable next_line : int;
  mutable source_map : Source_map.t;
  mutable expected_by_cc : line option;
      (** the line of the source that the C compiler takes the next one for, if
          a directive has said so *)
}

and line = { file : Path.t; number : int }

type t = {
  output : output;
  source_lines : Source.Lines.t Path.Map.t option;
  depth : int;
  place : Source_map.place option;
}

let create source_lines =
  let output =
    {
      buffer = Buffer.create 1024;
      next_line = 1;
      source_map = Source_map.empty;
      expected_by_cc = None;
    }
  in
  { output; source_lines; depth = 0; place = None }

let within t place = { t with place = Some place }

let within_part t span =
  match t.place with
  | Some place -> within t { place with span }
  | None -> failwith "a part of no file"

let indented t = { t with depth = t.depth + 1 }

let record output place =
  output.source_map <-
    Source_map.add ~line:output.next_line place output.source_map

let write_line output ~depth text =
  if String.contains text '\n' then failwith ("more than one line of C: " ^ text);
  if text <> "" then
    Buffer.add_string output.buffer (String.make (4 * depth) ' ');
  Buffer.add_string output.buffer text;
  Buffer.add_char output.buffer '\n';
  output.next_line <- output.next_line + 1;
  output.expected_by_cc <-
    Option.map
      (fun { file; number } -> { file; number = number + 1 })
      output.expected_by_cc

let source_line source_lines ({ file; span } : Source_map.place) =
  let lines = Path.Map.find file source_lines in
  let { Source.Lines.line; _ } = Source.Lines.position lines span.start in
  { file; number = line }

let write_directive output ~next directive =
  write_line output ~depth:0 directive;
  output.expected_by_cc <- Some next

let pp_file ppf file = C_print.pp_string ppf (Path.to_string file)

(* Only where the C compiler would count to another line by itself. A directive
   that does not name a file is about the one that was named last. *)
let write_line_directive_if_needed output ({ file; number } as next) =
  let write = write_directive output ~next in
  match output.expected_by_cc with
  | Some expected when Path.equal expected.file file ->
      if not (Int.equal expected.number number) then
        write (Format.asprintf "#line %d" number)
  | Some _ | None -> write (Format.asprintf "#line %d %a" number pp_file file)

let write_text t text =
  Option.iter (record t.output) t.place;
  write_line t.output ~depth:t.depth text

(* The line of the source that the next line of C is made from, if the C is to
   say so. *)
let line_to_tell t =
  match (t.source_lines, t.place) with
  | Some source_lines, Some place -> Some (source_line source_lines place)
  | None, _ | _, None -> None

(* The directive comes first, as it is a line of the C itself: [record] then has
   the number of the line that is written after it. *)
let line t format =
  let write text =
    Option.iter (write_line_directive_if_needed t.output) (line_to_tell t);
    write_text t text
  in
  Format.kasprintf write format

(* The 3 in `# 7 "main.clm" 3` says that what follows is of a system header, until
   the next such marker. The line and the file are still those of the source, for
   a debugger.

   Without them there is no name to give. Then 1 enters another file, and 2 goes
   back to this one, at the line after the marker.

   Such a marker is an extension, which `clam.h` allows between the two names. *)
let header_lines t lines =
  let write () =
    List.fold ~init:0
      (fun written line ->
        write_text t line;
        written + 1)
      lines
  in
  write_line t.output ~depth:0 "CLAM_LINE_MARKERS_BEGIN";
  (match line_to_tell t with
  | Some ({ file; number } as next) ->
      Format.asprintf "# %d %a 3" number pp_file file
      |> write_directive t.output ~next;
      let number = number + write () - 1 in
      Format.asprintf "# %d %a" number pp_file file
      |> write_directive t.output ~next:{ file; number }
  | None ->
      write_line t.output ~depth:0 {|# 1 "clam-headers" 1 3|};
      let _written : int = write () in
      Format.asprintf {|# %d "" 2|} (t.output.next_line + 1)
      |> write_line t.output ~depth:0);
  write_line t.output ~depth:0 "CLAM_LINE_MARKERS_END"

let text t = Buffer.contents t.output.buffer
let source_map t = t.output.source_map
