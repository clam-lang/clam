(* The queries of [Semantic] through a [Workspace]: what each finds at the
   names of a fixture of [Test_fixture] ([Fixture_queries]), and the few things
   that a fixture cannot show. *)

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

let%expect_test "the example of docs/internals/semantic.md" =
  let workspace =
    Semantic.Workspace.make
      ~header_directories:C_compiler.(header_directories clang)
      ~header_cache:(C_headers.Cache.create ())
      ~interface_store:(Interface_artifact.Store.create ())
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

let%expect_test "a file that cannot be checked goes nowhere" =
  let workspace =
    Semantic.Workspace.make
      ~header_directories:C_compiler.(header_directories clang)
      ~header_cache:(C_headers.Cache.create ())
      ~interface_store:(Interface_artifact.Store.create ())
      ~folders:[] ~analysed:[] []
  in
  (* Counted once, to be printed. *)
  Format.printf "%d targets@."
    ((List.length [@alert "-slow_search"])
       (Semantic.Definition.at Definition workspace
          (Path.of_string "gone.clm")
          Source.Offset.start_of_file));
  [%expect {| 0 targets |}]

let%expect_test "each query at the names of the example" =
  Fixture_queries.check
    [ Hover; Declaration; Definition; Highlight; References ]
    {|//- /shape.clmi
type Point = struct { int x; int y; };
| // decl:shape
//   ^^^^^ Point decl def
int sum(Point* p);
//  ^^^ sum decl
//      ^^^^^ Point
//- /shape.clm
int sum(Point* p) { return p.x + p.y; }
| // def:shape
//  ^^^ sum def
//      ^^^^^ Point
//- /main.clm
module shape = #include "shape";
//     ^^^^^ shape

int area(shape::Point* p) {
//       ^^^^^ shape
//              ^^^^^ Point
    auto copy = *p;
//       ^^^^ copy decl def
    return shape::sum(p) + copy.x;
//  | return
//         ^^^^^ shape
//                ^^^ sum
//                         ^^^^ copy
}
|};
  [%expect
    {|
    Point: type Point = struct {
        int x;
        int y;
    };
    sum: int sum(Point*)
    shape: module shape
    copy: Point copy
    return: nothing
    |}]

let%expect_test
    "two instances of a functor have one definition, and two parameters with \
     one module type do not" =
  Fixture_queries.check [ Highlight ]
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
//      ^^^^^^ checks

    int same(elem::Key a, elem::Key b) {
        checks++;
//      ^^^^^^ checks
        return elem::compare(a, b);
//                   ^^^^^^^ compare
    }
}

module tree(item : Ord) {
    int trees(item::Key a, item::Key b) { return item::compare(a, b); }
//                                                     ^^^^^^^ compare.2
}

module a = cell(int_ord);
module b = cell(int_ord);

int total() { return a::checks + b::checks; }
//                      ^^^^^^ checks
//                                  ^^^^^^ checks
|};
  [%expect {| |}]

let%expect_test "an open file that is not a module has no references" =
  (* Clam text in a C header that is open. Only modules are checked for
     references, and `Driver.analyse` would reject `x.h` too. *)
  Fixture_queries.check
    [ Declaration; Definition; References ]
    {|//- /shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
//  ^^^ sum decl
//- /shape.clm
int sum(Point* p) { return p.x + p.y; }
//  ^^^ sum def
//- /main.clm
module shape = #include "shape";

int area(shape::Point* p) { return shape::sum(p); }
//                                        ^^^ sum
//- /x.h
module shape = #include "shape";

int twice(shape::Point* p) { return 2 * shape::sum(p); }
|};
  [%expect {| |}]

(* The definition goes from a file in the folder of a symbolic link, and one
   check serves both paths: a fixture shows neither which check answers, nor
   two paths to one file. *)
let offset_of text snippet =
  let length = String.length snippet in
  let rec find from =
    if String.equal (String.sub text from length) snippet then
      Source.Offset.of_int from
    else find (from + 1)
  in
  find 0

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
  let workspace =
    Semantic.Workspace.make
      ~header_directories:C_compiler.(header_directories clang)
      ~header_cache:(C_headers.Cache.create ())
      ~interface_store:(Interface_artifact.Store.create ())
      ~folders:[ link ] ~analysed:[] []
  in
  (* the definition checks `shape.clm` beside `src/shape.clmi` *)
  Semantic.Definition.at Definition workspace
    Path.(source / "main.clm")
    (offset_of main "sum(p)")
  |> List.iter (fun ({ path; text; span; _ } : Semantic.Definition.target) ->
      Format.printf "`%s` in %a@."
        (Source.Span.text text span)
        Path.pp
        (Path.relative_to ~directory path));
  (match
     ( Semantic.Workspace.analysis workspace Path.(source / "shape.clm"),
       Semantic.Workspace.analysis workspace Path.(link / "shape.clm") )
   with
  | Ok through_source, Ok through_link ->
      Format.printf "one check: %b@." (through_source == through_link)
  | Error failure, _ | _, Error failure -> print_endline failure);
  [%expect {|
    `sum` in src/shape.clm
    one check: true
    |}]

let%expect_test "the references in the folders, but not in `_build`" =
  Fixture_queries.check
    [ Declaration; Definition; References ]
    {|//- /shape.clmi closed
type Point = struct { int x; int y; };
int sum(Point* p);
//  ^^^ sum decl
//- /shape.clm closed
int sum(Point* p) { return p.x + p.y; }
//  ^^^ sum def
//- /_build/shape.clmi closed
type Point = struct { int x; int y; };
int sum(Point* p);
//- /_build/shape.clm closed
int sum(Point* p) { return p.x + p.y; }
//- /main.clm
module shape = #include "shape";

int area(shape::Point* p) { return shape::sum(p); }
//                                        ^^^ sum
|};
  [%expect {| |}]
