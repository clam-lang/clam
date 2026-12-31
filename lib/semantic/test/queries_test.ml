(* The queries of [Semantic], through a [Workspace], with offsets and paths. *)

let shape_interface =
  {|type Point = struct { int x; int y; };
int sum(Point* p);
|}

let shape = {|int sum(Point* p) {
    return p.x + p.y;
}
|}

let main =
  {|module shape = #include "shape";

int area(shape::Point* p) {
    auto copy = *p;
    return shape::sum(p) + copy.x;
}
|}

let open_files files =
  List.map
    (fun (name, text) : Semantic.Workspace.open_file ->
      { path = Path.of_string name; text })
    files

let workspace ?(folders = []) files =
  Semantic.Workspace.make
    ~header_cache:(C_headers.Cache.create ())
    ~folders ~analysed:[] (open_files files)

let shape_workspace () =
  workspace
    [
      ("shape.clmi", shape_interface); ("shape.clm", shape); ("main.clm", main);
    ]

(* The offset of the start of [snippet], which is in [text] once. *)
let offset_of text snippet =
  let length = String.length snippet in
  let rec starts from found =
    if from + length > String.length text then found
    else if String.equal (String.sub text from length) snippet then
      starts (from + 1) (from :: found)
    else starts (from + 1) found
  in
  match starts 0 [] with
  | [ start ] -> Source.Offset.of_int start
  | [] | _ :: _ :: _ -> failwith ("not exactly one " ^ snippet)

(* The line of [text] that [span] starts on, without its indentation. *)
let line_of text (span : Source.Span.t) =
  let start = Source.Offset.to_int span.start in
  let line_start =
    match String.rindex_from_opt text (max 0 (start - 1)) '\n' with
    | Some newline when newline < start -> newline + 1
    | Some _ | None -> 0
  in
  let line_end =
    String.index_from_opt text start '\n'
    |> Option.value ~default:(String.length text)
  in
  String.trim (String.sub text line_start (line_end - line_start))

let print_place ~path ~text span =
  Format.printf "%a %a: %s@." Path.pp path Source.Span.pp span
    (line_of text span)

let print_targets targets =
  List.iter
    (fun ({ path; text; span; _ } : Semantic.Definition.target) ->
      print_place ~path ~text span)
    targets

let%expect_test "the example of docs/internals/semantic.md" =
  let workspace =
    Semantic.Workspace.make
      ~header_cache:(C_headers.Cache.create ())
      ~folders:[] ~analysed:[]
      [
        { path = Path.of_string "shape.clmi"; text = shape_interface };
        { path = Path.of_string "shape.clm"; text = shape };
        { path = Path.of_string "main.clm"; text = main };
      ]
  in
  Semantic.Definition.at Definition workspace
    (Path.of_string "main.clm")
    (Source.Offset.of_int 100 (* `sum` in `shape::sum` *))
  |> List.iter (fun ({ path; span; _ } : Semantic.Definition.target) ->
      Format.printf "%a %a@." Path.pp path Source.Span.pp span);
  [%expect {| shape.clm 4..7 |}]

let%expect_test "the declaration and the definition of a function" =
  let workspace = shape_workspace () in
  let sum = offset_of main "sum(p)" in
  let main_path = Path.of_string "main.clm" in
  print_targets (Semantic.Definition.at Declaration workspace main_path sum);
  print_targets (Semantic.Definition.at Definition workspace main_path sum);
  [%expect
    {|
    shape.clmi 43..46: int sum(Point* p);
    shape.clm 4..7: int sum(Point* p) {
    |}]

let%expect_test "a type that only the interface has is defined there" =
  let workspace = shape_workspace () in
  print_targets
    (Semantic.Definition.at Definition workspace
       (Path.of_string "main.clm")
       (offset_of main "Point* p"));
  [%expect {| shape.clmi 5..10: type Point = struct { int x; int y; }; |}]

let%expect_test "no name, and a file that cannot be checked, go nowhere" =
  let workspace = shape_workspace () in
  print_targets
    (Semantic.Definition.at Definition workspace
       (Path.of_string "main.clm")
       (offset_of main "return"));
  print_targets
    (Semantic.Definition.at Definition workspace
       (Path.of_string "gone.clm")
       Source.Offset.start_of_file);
  [%expect {| |}]

let print_spans text spans =
  List.iter
    (fun span ->
      Format.printf "%a: %s@." Source.Span.pp span (Source.Span.text text span))
    spans

let%expect_test "the names in a file that are the same thing" =
  let workspace = shape_workspace () in
  print_spans main
    (Semantic.References.in_file workspace
       (Path.of_string "main.clm")
       (offset_of main "copy.x"));
  [%expect {|
    71..75: copy
    109..113: copy
    |}]

let functors =
  {|module type Ord {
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

module tree(item : Ord) {
    int trees(item::Key a, item::Key b) { return item::compare(a, b); }
}

module a = cell(int_ord);
module b = cell(int_ord);

int total() { return a::checks + b::checks; }
|}

let%expect_test
    "two instances of a functor have one definition, and two parameters with \
     one module type do not" =
  let workspace = workspace [ ("main.clm", functors) ] in
  let in_file snippet =
    Semantic.References.in_file workspace
      (Path.of_string "main.clm")
      (offset_of functors snippet)
    |> List.iter (fun span ->
        Format.printf "%a: %s@." Source.Span.pp span (line_of functors span))
  in
  in_file "checks + b";
  in_file "compare(a, b);\n    }";
  [%expect
    {|
    189..195: int checks = 0;
    251..257: checks++;
    484..490: int total() { return a::checks + b::checks; }
    496..502: int total() { return a::checks + b::checks; }
    282..289: return elem::compare(a, b);
    |}]

let print_references references =
  List.iter
    (fun ({ path; text; names } : Semantic.References.file_references) ->
      List.iter (print_place ~path ~text) names)
    references

let%expect_test
    "the references in every file, with the declarations and without" =
  let workspace = shape_workspace () in
  let references ~include_declaration =
    Semantic.References.in_workspace workspace ~include_declaration
      (Path.of_string "main.clm")
      (offset_of main "sum(p)")
    |> print_references
  in
  references ~include_declaration:true;
  [%expect
    {|
    main.clm 100..103: return shape::sum(p) + copy.x;
    shape.clm 4..7: int sum(Point* p) {
    shape.clmi 43..46: int sum(Point* p);
    |}];
  references ~include_declaration:false;
  [%expect {| main.clm 100..103: return shape::sum(p) + copy.x; |}]

let%expect_test "an open file that is not a module has no references" =
  (* Clam text in a C header that is open. Only modules are checked for
     references, and `Driver.analyse` would reject `x.h` too. *)
  let header =
    {|module shape = #include "shape";

int twice(shape::Point* p) { return 2 * shape::sum(p); }
|}
  in
  let workspace =
    workspace
      [
        ("shape.clmi", shape_interface);
        ("shape.clm", shape);
        ("main.clm", main);
        ("x.h", header);
      ]
  in
  Semantic.References.in_workspace workspace ~include_declaration:true
    (Path.of_string "main.clm")
    (offset_of main "sum(p)")
  |> print_references;
  [%expect
    {|
    main.clm 100..103: return shape::sum(p) + copy.x;
    shape.clm 4..7: int sum(Point* p) {
    shape.clmi 43..46: int sum(Point* p);
    |}]

let%expect_test "a file reached by two paths is checked once" =
  Fs.with_temporary_directory ~prefix:"two-paths" @@ fun directory ->
  let source = Path.(directory / "src") in
  let link = Path.(directory / "link") in
  Fs.make_directory source;
  Fs.symlink ~target:source link;
  List.iter
    (fun (name, text) -> Fs.write Path.(source / name) text)
    [
      ("shape.clmi", shape_interface); ("shape.clm", shape); ("main.clm", main);
    ];
  let workspace = workspace ~folders:[ link ] [] in
  (* the definition checks `shape.clm` beside `src/shape.clmi` *)
  Semantic.Definition.at Definition workspace
    Path.(source / "main.clm")
    (offset_of main "sum(p)")
  |> List.iter (fun ({ path; text; span; _ } : Semantic.Definition.target) ->
      print_place ~path:(Path.relative_to ~directory path) ~text span);
  (match
     ( Semantic.Workspace.analysis workspace Path.(source / "shape.clm"),
       Semantic.Workspace.analysis workspace Path.(link / "shape.clm") )
   with
  | Ok through_source, Ok through_link ->
      Format.printf "one check: %b@." (through_source == through_link)
  | Error failure, _ | _, Error failure -> print_endline failure);
  [%expect
    {|
    src/shape.clm 4..7: int sum(Point* p) {
    one check: true
    |}]

let%expect_test "the references in the folders, but not in `_build`" =
  Fs.with_temporary_directory ~prefix:"references" @@ fun directory ->
  let in_directory name = Path.(directory / name) in
  Fs.make_directory (in_directory "_build");
  List.iter
    (fun (name, text) -> Fs.write (in_directory name) text)
    [
      ("shape.clmi", shape_interface);
      ("shape.clm", shape);
      ("_build/shape.clm", shape);
      ("main.clm", "");
    ];
  (* The text of `main.clm` that is open is not saved. *)
  let workspace =
    workspace ~folders:[ directory ]
      [ (Path.to_string (in_directory "main.clm"), main) ]
  in
  Semantic.References.in_workspace workspace ~include_declaration:true
    (in_directory "main.clm") (offset_of main "sum(p)")
  |> List.iter
       (fun ({ path; text; names } : Semantic.References.file_references) ->
         List.iter
           (print_place ~path:(Path.relative_to ~directory path) ~text)
           names);
  [%expect
    {|
    main.clm 100..103: return shape::sum(p) + copy.x;
    shape.clm 4..7: int sum(Point* p) {
    shape.clmi 43..46: int sum(Point* p);
    |}]

let%expect_test "the summary of a name" =
  let workspace = shape_workspace () in
  let summary snippet =
    match
      Semantic.Summary.at workspace
        (Path.of_string "main.clm")
        (offset_of main snippet)
    with
    | Some { span; text } ->
        Format.printf "%s:@.%s@." (Source.Span.text main span) text
    | None -> Format.printf "nothing@."
  in
  summary "sum(p)";
  summary "copy.x";
  summary "Point* p";
  summary "shape::Point";
  summary "return";
  [%expect
    {|
    sum:
    int sum(Point*)
    copy:
    Point copy
    Point:
    type Point = struct {
        int x;
        int y;
    };
    shape:
    module shape
    nothing
    |}]

let%expect_test "the summary of what a name stands for, without its offset" =
  let workspace = shape_workspace () in
  match Semantic.Workspace.analysis workspace (Path.of_string "main.clm") with
  | Error failure -> print_endline failure
  | Ok analysis ->
      Semantic.Name.spelled analysis "sum"
      |> List.iter (fun ({ referent; _ } : Semantic.Name.t) ->
          Semantic.Summary.of_referent workspace analysis referent
          |> Option.value ~default:"nothing"
          |> print_endline);
      [%expect {| int sum(Point*) |}]
