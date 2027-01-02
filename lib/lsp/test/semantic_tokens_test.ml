(* The request [textDocument/semanticTokens/full], from the editor to
   [Semantic.Name_kinds] and back. Which kind a name has is tested in
   lib/semantic/test. *)

open Client

(* The text before the names counts differently in bytes and in UTF-16. *)
let files =
  {|//- /coll.clmi
module type Any { type Key; }
module cell(elem : Any) : { int calls; };
type Color = enum { RED, GREEN };
type Point = struct { int x; };
int sum(Point* p);
//- /main.clm
module coll = #include "coll";

/* é𝑥 */ constexpr int LIMIT = 3; /* é𝑥 */ int other = LIMIT;

int f(coll::Point p) { /* é𝑥 */ return coll::sum(&p) + p.x + (coll::RED == coll::GREEN); }
|}

let%expect_test "each kind of name" =
  print_semantic_tokens files;
  [%expect
    {|
    //- /coll.clmi
    module type Any { type Key; }
    //          ^^^ interface declaration
    //                     ^^^ type declaration abstract
    module cell(elem : Any) : { int calls; };
    //     ^^^^ namespace declaration
    //          ^^^^ namespace declaration
    //                 ^^^ interface
    //                              ^^^^^ variable declaration
    type Color = enum { RED, GREEN };
    //   ^^^^^ type declaration
    //                  ^^^ enumMember declaration readonly
    //                       ^^^^^ enumMember declaration readonly
    type Point = struct { int x; };
    //   ^^^^^ type declaration
    //                        ^ property declaration
    int sum(Point* p);
    //  ^^^ function declaration
    //      ^^^^^ type
    //- /main.clm
    module coll = #include "coll";
    //     ^^^^ namespace

    /* é𝑥 */ constexpr int LIMIT = 3; /* é𝑥 */ int other = LIMIT;
    //                     ^^^^^ variable declaration readonly
    //                                             ^^^^^ variable declaration
    //                                                     ^^^^^ variable readonly

    int f(coll::Point p) { /* é𝑥 */ return coll::sum(&p) + p.x + (coll::RED == coll::GREEN); }
    //  ^ function declaration
    //    ^^^^ namespace
    //          ^^^^^ type
    //                ^ parameter declaration
    //                                     ^^^^ namespace
    //                                           ^^^ function
    //                                                ^ parameter
    //                                                     ^ parameter
    //                                                       ^ property
    //                                                            ^^^^ namespace
    //                                                                  ^^^ enumMember readonly
    //                                                                         ^^^^ namespace
    //                                                                               ^^^^^ enumMember readonly
    |}]

let%expect_test "a client that counts bytes" =
  print_semantic_tokens ~encoding:Utf_8 files;
  [%expect
    {|
    //- /coll.clmi
    module type Any { type Key; }
    //          ^^^ interface declaration
    //                     ^^^ type declaration abstract
    module cell(elem : Any) : { int calls; };
    //     ^^^^ namespace declaration
    //          ^^^^ namespace declaration
    //                 ^^^ interface
    //                              ^^^^^ variable declaration
    type Color = enum { RED, GREEN };
    //   ^^^^^ type declaration
    //                  ^^^ enumMember declaration readonly
    //                       ^^^^^ enumMember declaration readonly
    type Point = struct { int x; };
    //   ^^^^^ type declaration
    //                        ^ property declaration
    int sum(Point* p);
    //  ^^^ function declaration
    //      ^^^^^ type
    //- /main.clm
    module coll = #include "coll";
    //     ^^^^ namespace

    /* é𝑥 */ constexpr int LIMIT = 3; /* é𝑥 */ int other = LIMIT;
    //                     ^^^^^ variable declaration readonly
    //                                             ^^^^^ variable declaration
    //                                                     ^^^^^ variable readonly

    int f(coll::Point p) { /* é𝑥 */ return coll::sum(&p) + p.x + (coll::RED == coll::GREEN); }
    //  ^ function declaration
    //    ^^^^ namespace
    //          ^^^^^ type
    //                ^ parameter declaration
    //                                     ^^^^ namespace
    //                                           ^^^ function
    //                                                ^ parameter
    //                                                     ^ parameter
    //                                                       ^ property
    //                                                            ^^^^ namespace
    //                                                                  ^^^ enumMember readonly
    //                                                                         ^^^^ namespace
    //                                                                               ^^^^^ enumMember readonly
    |}]

let%expect_test "what a system header declares" =
  print_semantic_tokens
    {|module c = #include "<stdlib.h>";
int f(int n) { return c::abs(n) + c::EXIT_FAILURE; }
|};
  [%expect
    {|
    module c = #include "<stdlib.h>";
    //     ^ namespace
    int f(int n) { return c::abs(n) + c::EXIT_FAILURE; }
    //  ^ function declaration
    //        ^ parameter declaration
    //                    ^ namespace
    //                       ^^^ function defaultLibrary
    //                           ^ parameter
    //                                ^ namespace
    //                                   ^^^^^^^^^^^^ variable readonly defaultLibrary
    |}]

let%expect_test "a name that is spliced over two lines is left out" =
  print_semantic_tokens {|int first = 1; int sec\
ond = 2; int third = 3;
|};
  [%expect
    {|
    int first = 1; int sec\
    //  ^^^^^ variable declaration
    ond = 2; int third = 3;
    //           ^^^^^ variable declaration
    |}]

let%expect_test "the numbers of the example of semantic_tokens.mli" =
  session @@ fun session ->
  open_file session
    ( "main.clm",
      {|constexpr int LIMIT = 3;
int twice(int n) { return n * LIMIT; }
|} );
  (match
     session.answer_of "textDocument/semanticTokens/full"
       [ text_document session.directory "main.clm" ]
   with
  | Ok answer -> print_endline (Json.to_string answer)
  | Error error -> print_endline (Json.to_string error));
  [%expect
    {| {"data":[0,14,5,5,3,1,4,5,3,1,0,10,1,4,1,0,12,1,4,0,0,4,5,5,2]} |}]

let%expect_test "what the server says that the numbers mean" =
  capability "semanticTokensProvider";
  [%expect
    {| {"full":true,"legend":{"tokenModifiers":["declaration","readonly","abstract","defaultLibrary"],"tokenTypes":["namespace","interface","type","function","parameter","variable","enumMember","property"]}} |}]
