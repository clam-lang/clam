(* An index of a small project, encoded, decoded again, and printed: each
   occurrence with the text that its range has in the file. *)

let files =
  [
    ( "shape.clmi",
      {|type Point = struct { int x; int y; };
int sum(Point* p);
|} );
    ("shape.clm", {|int sum(Point* p) {
    return p.x + p.y;
}
|});
    ( "main.clm",
      {|module shape = #include "shape";

module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module int_ord {
    type Key = int;

    int compare(int a, int b) { return a - b; }
}

module cell(elem : Ord) {
    int checks = 0;

    int same(elem::Key a, elem::Key b) {
        checks++;
        return elem::compare(a, b);
    }
}

module a = cell(int_ord);
module b = cell(int_ord);

type Color = enum : int { RED, GREEN };

int area(shape::Point* p) {
    auto word = "日本"; auto copy = *p;
    Color color = GREEN;
    return shape::sum(p) + copy.x + a::checks + b::checks + (color == RED);
}
|}
    );
  ]

(* The bytes from [start] to [stop] of the line [line] of [text], all from 0. *)
let text_at text ~line ~start ~stop =
  let line_text = (Array.of_list (String.split_on_char '\n' text)).(line) in
  String.sub line_text start (stop - start)

let print_occurrence ~text (occurrence : Scip_proto.occurrence) =
  match occurrence.typed_range with
  | Some (Single_line_range { line; start_character; end_character; _ }) ->
      let line = Int32.to_int line
      and start = Int32.to_int start_character
      and stop = Int32.to_int end_character in
      Format.printf "  %d:%d-%d %-7s %2ld %s@." line start stop
        (text_at text ~line ~start ~stop)
        occurrence.symbol_roles occurrence.symbol
  | Some
      (Multi_line_range
         { start_line; start_character; end_line; end_character; _ }) ->
      Format.printf "  %ld:%ld-%ld:%ld %2ld %s@." start_line start_character
        end_line end_character occurrence.symbol_roles occurrence.symbol
  | None -> Format.printf "  no range@."

let print_symbol (information : Scip_proto.symbol_information) =
  Format.printf "  %s, %s@." information.symbol information.display_name;
  Option.iter
    (fun (signature : Scip_proto.signature) ->
      Format.printf "    %s: %s@." signature.language
        (String.concat "\n    " (String.split_on_char '\n' signature.text)))
    information.signature_documentation;
  List.iter
    (fun (relationship : Scip_proto.relationship) ->
      Format.printf "    defined by %s: %b@." relationship.symbol
        relationship.is_definition)
    information.relationships

(* The diagnostics of each module file under [directory], its index, and the
   index encoded and decoded again. *)
let print_index ?(root = fun directory -> directory) directory =
  let root = root directory in
  let workspace =
    Semantic.Workspace.make
      ~header_directories:C_compiler.(header_directories clang)
      ~header_cache:(C_headers.Cache.create ())
      ~interface_store:(Interface_artifact.Store.create ())
      ~folders:[ root ] ~analysed:[] []
  in
  let relative path =
    Path.relative_to ~directory:(Fs.canonicalize directory) path
  in
  List.iter
    (fun ({ path; _ } : Semantic.Workspace.open_file) ->
      match Semantic.Workspace.analysis workspace path with
      | Ok analysis ->
          List.iter
            (fun diagnostic ->
              print_endline (Source.Diagnostic.to_string diagnostic))
            analysis.diagnostics
      | Error _ -> ())
    (Semantic.Workspace.module_files workspace);
  let { index; outside_root; not_checked } : Scip_index.outcome =
    Scip_index.index ~root workspace
  in
  List.iter
    (fun path -> Format.printf "outside the root: %a@." Path.pp (relative path))
    outside_root;
  List.iter
    (fun (path, _) -> Format.printf "not checked: %a@." Path.pp (relative path))
    not_checked;
  let index =
    Scip_proto.decode_pb_index
      (Pbrt.Decoder.of_string (Scip_index.encode index))
  in
  Option.iter
    (fun (metadata : Scip_proto.metadata) ->
      let uri = "file://" ^ Path.to_string (Fs.canonicalize root) in
      Format.printf "tool %s, root %b, encoding %s@."
        (Option.fold ~none:"none"
           ~some:(fun (tool : Scip_proto.tool_info) -> tool.name)
           metadata.tool_info)
        (String.equal metadata.project_root uri)
        (match metadata.text_document_encoding with
        | Utf8 -> "UTF-8"
        | Utf16 | Unspecified_text_encoding -> "other"))
    index.metadata;
  List.iter
    (fun (document : Scip_proto.document) ->
      Format.printf "%s, %s, %s@." document.relative_path document.language
        (match document.position_encoding with
        | Utf8_code_unit_offset_from_line_start -> "bytes"
        | Utf16_code_unit_offset_from_line_start
        | Utf32_code_unit_offset_from_line_start | Unspecified_position_encoding
          ->
            "other");
      let text = Fs.read Path.(root / document.relative_path) in
      List.iter (print_occurrence ~text) document.occurrences;
      print_endline " symbols:";
      List.iter print_symbol document.symbols)
    index.documents

let%expect_test "an index of a project, decoded again" =
  Fs.with_temporary_directory ~prefix:"scip" @@ fun directory ->
  List.iter (fun (name, text) -> Fs.write Path.(directory / name) text) files;
  print_index directory;
  [%expect
    {|
    tool clam-scip, root true, encoding UTF-8
    main.clm, clam, bytes
      0:7-12 shape    0 clam . . . `shape.clm`/0.
      2:12-15 Ord      1 clam . . . `main.clm`/46.
      3:9-12 Key      1 clam . . . `main.clm`/61.
      4:8-15 compare  1 clam . . . `main.clm`/74.
      4:16-19 Key      0 clam . . . `main.clm`/61.
      4:23-26 Key      0 clam . . . `main.clm`/61.
      7:7-14 int_ord  1 clam . . . `main.clm`/107.
      8:9-12 Key      1 clam . . . `main.clm`/126.
      10:8-15 compare  1 clam . . . `main.clm`/146.
      10:20-21 a        1 local 0
      10:27-28 b        1 local 1
      10:39-40 a        0 local 0
      10:43-44 b        0 local 1
      13:7-11 cell     1 clam . . . `main.clm`/196.
      13:12-16 elem     1 clam . . . `main.clm`/201.
      13:19-22 Ord      0 clam . . . `main.clm`/46.
      14:8-14 checks   1 clam . . . `main.clm`/223.
      16:8-12 same     1 clam . . . `main.clm`/244.
      16:13-17 elem     0 clam . . . `main.clm`/201.
      16:19-22 Key      0 local 2
      16:23-24 a        1 local 3
      16:26-30 elem     0 clam . . . `main.clm`/201.
      16:32-35 Key      0 local 2
      16:36-37 b        1 local 4
      17:8-14 checks   0 clam . . . `main.clm`/223.
      18:15-19 elem     0 clam . . . `main.clm`/201.
      18:21-28 compare  0 local 5
      18:29-30 a        0 local 3
      18:32-33 b        0 local 4
      22:7-8 a        1 clam . . . `main.clm`/347.
      22:11-15 cell     0 clam . . . `main.clm`/196.
      22:16-23 int_ord  0 clam . . . `main.clm`/107.
      23:7-8 b        1 clam . . . `main.clm`/373.
      23:11-15 cell     0 clam . . . `main.clm`/196.
      23:16-23 int_ord  0 clam . . . `main.clm`/107.
      25:5-10 Color    1 clam . . . `main.clm`/398.
      25:26-29 RED      1 clam . . . `main.clm`/419.
      25:31-36 GREEN    1 clam . . . `main.clm`/424.
      27:4-8 area     1 clam . . . `main.clm`/438.
      27:9-14 shape    0 clam . . . `shape.clm`/0.
      27:16-21 Point    0 clam . . . `shape.clmi`/5.
      27:23-24 p        1 local 6
      28:9-13 word     1 local 7
      28:31-35 copy     1 local 8
      28:39-40 p        0 local 6
      29:4-9 Color    0 clam . . . `main.clm`/398.
      29:10-15 color    1 local 9
      29:18-23 GREEN    0 clam . . . `main.clm`/424.
      30:11-16 shape    0 clam . . . `shape.clm`/0.
      30:18-21 sum      0 clam . . . `shape.clm`/4.
      30:22-23 p        0 local 6
      30:27-31 copy     0 local 8
      30:32-33 x        0 clam . . . `shape.clmi`/26.
      30:36-37 a        0 clam . . . `main.clm`/347.
      30:39-45 checks   0 clam . . . `main.clm`/223.
      30:48-49 b        0 clam . . . `main.clm`/373.
      30:51-57 checks   0 clam . . . `main.clm`/223.
      30:61-66 color    0 local 9
      30:70-73 RED      0 clam . . . `main.clm`/419.
     symbols:
      clam . . . `main.clm`/46., Ord
        clam: module type Ord
      clam . . . `main.clm`/61., Key
        clam: type Key;
      clam . . . `main.clm`/74., compare
        clam: int compare(Key, Key)
      clam . . . `main.clm`/107., int_ord
        clam: module int_ord
      clam . . . `main.clm`/126., Key
        clam: type Key = int;
      clam . . . `main.clm`/146., compare
        clam: int compare(int, int)
      clam . . . `main.clm`/196., cell
        clam: module cell(elem : Ord)
      clam . . . `main.clm`/201., elem
        clam: module elem
      clam . . . `main.clm`/223., checks
        clam: int checks
      clam . . . `main.clm`/244., same
        clam: int same(Key, Key)
      clam . . . `main.clm`/347., a
        clam: module a
      clam . . . `main.clm`/373., b
        clam: module b
      clam . . . `main.clm`/398., Color
        clam: type Color = enum : int;
      clam . . . `main.clm`/419., RED
        clam: Color RED = 0
      clam . . . `main.clm`/424., GREEN
        clam: Color GREEN = 1
      clam . . . `main.clm`/438., area
        clam: int area(Point*)
      local 0, a
        clam: int a
      local 1, b
        clam: int b
      local 2, Key
        clam: type Key;
        defined by clam . . . `main.clm`/61.: true
      local 3, a
        clam: Key a
      local 4, b
        clam: Key b
      local 5, compare
        clam: int compare(Key, Key)
        defined by clam . . . `main.clm`/74.: true
      local 6, p
        clam: Point* p
      local 7, word
        clam: const char[] word
      local 8, copy
        clam: Point copy
      local 9, color
        clam: Color color
    shape.clm, clam, bytes
      0:4-7 sum      1 clam . . . `shape.clm`/4.
      0:8-13 Point    0 clam . . . `shape.clmi`/5.
      0:15-16 p        1 local 0
      1:11-12 p        0 local 0
      1:13-14 x        0 clam . . . `shape.clmi`/26.
      1:17-18 p        0 local 0
      1:19-20 y        0 clam . . . `shape.clmi`/33.
     symbols:
      clam . . . `shape.clm`/4., sum
        clam: int sum(Point*)
      local 0, p
        clam: Point* p
    shape.clmi, clam, bytes
      0:5-10 Point    1 clam . . . `shape.clmi`/5.
      0:26-27 x        1 clam . . . `shape.clmi`/26.
      0:33-34 y        1 clam . . . `shape.clmi`/33.
      1:4-7 sum     64 clam . . . `shape.clm`/4.
      1:8-13 Point    0 clam . . . `shape.clmi`/5.
     symbols:
      clam . . . `shape.clmi`/5., Point
        clam: type Point = struct {
            int x;
            int y;
        };
      clam . . . `shape.clmi`/26., x
        clam: int x
      clam . . . `shape.clmi`/33., y
        clam: int y
    |}]

let%expect_test "a constexpr function in an interface has its locals" =
  Fs.with_temporary_directory ~prefix:"scip" @@ fun directory ->
  Fs.write
    Path.(directory / "table.clmi")
    {|constexpr int rows(int n) { int twice = n * 2; return twice; }
|};
  Fs.write
    Path.(directory / "table.clm")
    {|int columns(int n) { return rows(n); }
|};
  print_index directory;
  [%expect
    {|
    tool clam-scip, root true, encoding UTF-8
    table.clm, clam, bytes
      0:4-11 columns  1 clam . . . `table.clm`/4.
      0:16-17 n        1 local 0
      0:28-32 rows     0 clam . . . `table.clmi`/14.
      0:33-34 n        0 local 0
     symbols:
      clam . . . `table.clm`/4., columns
        clam: int columns(int)
      local 0, n
        clam: int n
    table.clmi, clam, bytes
      0:14-18 rows     1 clam . . . `table.clmi`/14.
      0:23-24 n        1 local 0
      0:32-37 twice    1 local 1
      0:40-41 n        0 local 0
      0:54-59 twice    0 local 1
     symbols:
      clam . . . `table.clmi`/14., rows
        clam: constexpr int rows(int)
      local 0, n
        clam: int n
      local 1, twice
        clam: int twice
    |}]

let%expect_test "a name that a backslash and a newline splice has two lines" =
  Fs.with_temporary_directory ~prefix:"scip" @@ fun directory ->
  Fs.write Path.(directory / "main.clm") "int su\\\nm(int a) { return a; }\n";
  print_index directory;
  [%expect
    {|
    tool clam-scip, root true, encoding UTF-8
    main.clm, clam, bytes
      0:4-1:1  1 clam . . . `main.clm`/4.
      1:6-7 a        1 local 0
      1:18-19 a        0 local 0
     symbols:
      clam . . . `main.clm`/4., sum
        clam: int sum(int)
      local 0, a
        clam: int a
    |}]

let%expect_test "a backtick in a path is doubled in a symbol" =
  Fs.with_temporary_directory ~prefix:"scip" @@ fun directory ->
  Fs.make_directory Path.(directory / "odd`name");
  Fs.write Path.(directory / "odd`name" / "main.clm") "int answer = 42;\n";
  print_index directory;
  [%expect
    {|
    tool clam-scip, root true, encoding UTF-8
    odd`name/main.clm, clam, bytes
      0:4-10 answer   1 clam . . . `odd``name/main.clm`/4.
     symbols:
      clam . . . `odd``name/main.clm`/4., answer
        clam: int answer
    |}]

let%expect_test "a file that cannot be checked has a document with no names" =
  (* The directory `main.clmi` is where `main.clm` has its interface, and
     cannot be read *)
  Fs.with_temporary_directory ~prefix:"scip" @@ fun directory ->
  Fs.write Path.(directory / "main.clm") "int answer = 42;\n";
  Fs.make_directory Path.(directory / "main.clmi");
  Fs.write Path.(directory / "other.clm") "int other = 1;\n";
  print_index directory;
  [%expect
    {|
    not checked: main.clm
    tool clam-scip, root true, encoding UTF-8
    main.clm, clam, bytes
     symbols:
    other.clm, clam, bytes
      0:4-9 other    1 clam . . . `other.clm`/4.
     symbols:
      clam . . . `other.clm`/4., other
        clam: int other
    |}]

let%expect_test "a link to a file outside the root has no document" =
  Fs.with_temporary_directory ~prefix:"scip" @@ fun directory ->
  Fs.make_directory Path.(directory / "root");
  Fs.make_directory Path.(directory / "outside");
  Fs.write Path.(directory / "root" / "main.clm") "int answer = 42;\n";
  Fs.write Path.(directory / "outside" / "far.clm") "int far = 1;\n";
  Fs.symlink
    ~target:Path.(directory / "outside" / "far.clm")
    Path.(directory / "root" / "far.clm");
  print_index ~root:(fun directory -> Path.(directory / "root")) directory;
  [%expect
    {|
    outside the root: outside/far.clm
    tool clam-scip, root true, encoding UTF-8
    main.clm, clam, bytes
      0:4-10 answer   1 clam . . . `main.clm`/4.
     symbols:
      clam . . . `main.clm`/4., answer
        clam: int answer
    |}]
