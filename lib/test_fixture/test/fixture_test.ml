open Test_fixture

(* Each file with its text, and each mark with its span and its label, then the
   fixture as [Fixture.render] writes it again. *)
let show text =
  let fixture = Fixture.parse text in
  List.iter
    (fun ({ path; presence; text } : Fixture.file) ->
      let presence =
        match presence with
        | Open -> "open"
        | Saved -> "saved"
        | Closed -> "closed"
      in
      Format.printf "%a, %s: %S@." Path.pp path presence text)
    fixture.files;
  List.iter
    (fun ({ path; span; label } : Fixture.mark) ->
      let file =
        List.find
          (fun (file : Fixture.file) -> Path.equal file.path path)
          fixture.files
      in
      Format.printf "%a %a %S: %s@." Path.pp path Source.Span.pp span
        (Source.Span.text file.text span)
        label)
    fixture.marks;
  print_string "--\n";
  print_string (Fixture.render fixture)

let%expect_test "one file, with a mark under a line" =
  show {|int sum(int a) {
//  ^^^ sum def
    return a;
}
|};
  [%expect
    {|
    main.clm, open: "int sum(int a) {\n    return a;\n}\n"
    main.clm 4..7 "sum": sum def
    --
    int sum(int a) {
    //  ^^^ sum def
        return a;
    }
    |}]

let%expect_test "several marks under one line, in the order of their spans" =
  show
    {|int sum(int a, int b) { return a + b; }
//                             ^ a
//                                 ^ b
//          ^ a def
|};
  [%expect
    {|
    main.clm, open: "int sum(int a, int b) { return a + b; }\n"
    main.clm 31..32 "a": a
    main.clm 35..36 "b": b
    main.clm 12..13 "a": a def
    --
    int sum(int a, int b) { return a + b; }
    //          ^ a def
    //                             ^ a
    //                                 ^ b
    |}]

let%expect_test
    "a mark under the last line, and a file with no newline at its end" =
  show {|//- /a.clm
int a;
//  ^ a
//- /b.clm closed
int b;|};
  [%expect
    {|
    a.clm, open: "int a;\n"
    b.clm, closed: "int b;"
    a.clm 4..5 "a": a
    --
    //- /a.clm
    int a;
    //  ^ a
    //- /b.clm closed
    int b;
    |}]

let%expect_test "marks at the first two columns, and places between two bytes" =
  show
    {|Point copy(Point p) {
^^^^^ // Point
 | // inside
//    | before
    return p;
}
|};
  [%expect
    {|
    main.clm, open: "Point copy(Point p) {\n    return p;\n}\n"
    main.clm 0..5 "Point": Point
    main.clm 1..1 "": inside
    main.clm 6..6 "": before
    --
    Point copy(Point p) {
    ^^^^^ // Point
     | // inside
    //    | before
        return p;
    }
    |}]

let%expect_test "several files, open, saved and closed, with marks in each" =
  show
    {|//- /shape.clmi saved
type Point = struct { int x; int y; };
//   ^^^^^ Point decl def
//- /lib/shape.h closed
int area(void);
//  ^^^^ area
//- /main.clm
module shape = #include "shape";
|};
  [%expect
    {|
    shape.clmi, saved: "type Point = struct { int x; int y; };\n"
    lib/shape.h, closed: "int area(void);\n"
    main.clm, open: "module shape = #include \"shape\";\n"
    shape.clmi 5..10 "Point": Point decl def
    lib/shape.h 4..8 "area": area
    --
    //- /shape.clmi saved
    type Point = struct { int x; int y; };
    //   ^^^^^ Point decl def
    //- /lib/shape.h closed
    int area(void);
    //  ^^^^ area
    //- /main.clm
    module shape = #include "shape";
    |}]

let%expect_test "a column is a character, and not a byte" =
  show
    {|/* é𝑥 */ int sum(int a);
//           ^^^ sum decl
//                   ^ a
|};
  [%expect
    {|
    main.clm, open: "/* \195\169\240\157\145\165 */ int sum(int a);\n"
    main.clm 17..20 "sum": sum decl
    main.clm 25..26 "a": a
    --
    /* é𝑥 */ int sum(int a);
    //           ^^^ sum decl
    //                   ^ a
    |}]

let%expect_test "a symbolic link, which has no text" =
  show
    {|//- /link -> /real
//- /real/shape.clmi closed
int one();
//- /link/main.clm
module shape = #include "shape";
|};
  [%expect
    {|
    real/shape.clmi, closed: "int one();\n"
    link/main.clm, open: "module shape = #include \"shape\";\n"
    --
    //- /link -> /real
    //- /real/shape.clmi closed
    int one();
    //- /link/main.clm
    module shape = #include "shape";
    |}]

let%expect_test "a comment that is no mark stays in the text" =
  show {|int x; // ^ not a mark
//  ^ x
//^nor this
|};
  [%expect
    {|
    main.clm, open: "int x; // ^ not a mark\n//^nor this\n"
    main.clm 4..5 "x": x
    --
    int x; // ^ not a mark
    //  ^ x
    //^nor this
    |}]

let%expect_test
    "a mark with no line above it, one past its line, and a presence that is \
     not one" =
  let fails text =
    match Fixture.parse text with
    | _ -> print_endline "parsed"
    | exception Invalid_argument message -> print_endline message
  in
  fails {|//  ^ x
int x;
|};
  fails {|int x;
//     ^^ x
|};
  fails {|//- /a.clm opened
|};
  fails {|//- /link -> /real
int x;
|};
  [%expect
    {|
    main.clm: a mark `x` with no line above it
    main.clm: the mark `x` goes past the end of its line
    a.clm: `opened` is not `saved`, `closed` or `-> /TARGET`
    link: a link with lines after it
    |}]

let%expect_test "the files on disk, in a directory" =
  let fixture =
    Fixture.parse
      {|//- /open.clm
int a;
//- /lib/saved.clm saved
int b;
//- /closed.h closed
int c;
//- /linked -> /lib
|}
  in
  Fs.with_temporary_directory ~prefix:"fixture" (fun directory ->
      Fixture.write fixture directory;
      List.iter
        (fun name ->
          let path = Path.(directory / name) in
          Format.printf "%s: %s@." name
            (if Fs.exists path then String.escaped (Fs.read path)
             else "not on disk"))
        [ "open.clm"; "lib/saved.clm"; "closed.h"; "linked/saved.clm" ]);
  [%expect
    {|
    open.clm: not on disk
    lib/saved.clm: int b;\n
    closed.h: int c;\n
    linked/saved.clm: int b;\n
    |}]
