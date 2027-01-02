(* The request [textDocument/completion], from the editor to
   [Semantic.Completion] and back. What is offered where is tested in
   lib/semantic/test. *)

open Client

(* The text before the names counts differently in bytes and in UTF-16. *)
let files =
  {|//- /coll.clmi
module type Any { type Key; }
module cell(elem : Any) : { int calls; };
module ints : Any;
constexpr int limit = 3;
int size;
int count(int a);
//- /main.clm
module coll = #include "coll";

/* é𝑥 */ using coll::;
//                   | offers: Any module type, cell module, count function, ints module, limit constant, size variable
//                   ^ error: expected a name or `{`, found `;` | expected a name or `{`
int twice(int a) { /* é𝑥 */ return coll::co(a); }
//                                   | offers: nothing
//                                       ^^ error: cannot find `co` in module `coll` | not found in `coll`
//                                         | offers for co: count function, ints module, limit constant, size variable
int first(int a) { return a; }
//                        | offers: nothing
|}

let%expect_test "the kinds of names, and the word that is replaced" =
  check_completion files

let%expect_test "a client that counts bytes" =
  check_completion ~encoding:Utf_8 files

let%expect_test "a name that was just typed, and one that is a keyword" =
  (* The editor sends the `::` and asks without waiting for the diagnostics. The
     answer is about the text with the `::`, and about the `lib.clm` that is open
     and not saved. *)
  session @@ fun session ->
  let main body =
    ( "main.clm",
      Format.sprintf {|module lib = #include "lib";
int f() { return %s; }
|}
        body )
  in
  open_file session ("lib.clm", "int old = 1;\n");
  open_file session (main "1");
  ignore (session.received session.open_files);
  change_file session ("lib.clm", "int `type` = 1;\n");
  change_file session (main "lib::");
  (match
     session.answer_of "textDocument/completion"
       [
         text_document session.directory "main.clm";
         ("position", `Assoc [ ("line", `Int 1); ("character", `Int 22) ]);
         ( "context",
           `Assoc [ ("triggerKind", `Int 2); ("triggerCharacter", `String ":") ]
         );
       ]
   with
  | Ok answer -> print_endline (Json.pretty_to_string answer)
  | Error error -> print_endline (Json.to_string error));
  [%expect
    {|
    {
      "isIncomplete": false,
      "items": [
        {
          "kind": 6,
          "label": "type",
          "textEdit": {
            "newText": "`type`",
            "range": {
              "end": { "character": 22, "line": 1 },
              "start": { "character": 22, "line": 1 }
            }
          }
        }
      ]
    }
    |}]

let%expect_test "the server asks for a request at a `:`, a `.` and a `>`" =
  capability "completionProvider";
  [%expect {| {"triggerCharacters":[":",".",">"]} |}]

let%expect_test "a member, where the operator before it stays" =
  check_completion
    {|//- /main.clm
type Point = struct { int x; int y; };
int first(Point* p) { /* é𝑥 */ return p.x; }
//                                      | offers: x member, y member
//                                       | offers for x: x member, y member
|}

let%expect_test "a member of an optional: one edit has the operator too" =
  print_completed
    {|//- /main.clm
type Person = struct { int id; int age; };
int first(Person*? p) { return p.ag; }
//                                 | age
|};
  [%expect
    {|
    {
      "filterText": ".age",
      "kind": 5,
      "label": "age",
      "sortText": "000001",
      "textEdit": {
        "newText": "!.age",
        "range": {
          "end": { "character": 35, "line": 1 },
          "start": { "character": 32, "line": 1 }
        }
      }
    }
    type Person = struct { int id; int age; };
    int first(Person*? p) { return p!.age; }
    |}]

let%expect_test "a member that is a keyword, after bytes that are not ASCII" =
  print_completed
    {|//- /main.clm
type Person = struct { int id; int `type`; };
int first(Person*? p) { /* é𝑥 */ return p.ty; }
//                                          | type
|};
  [%expect
    {|
    {
      "filterText": ".type",
      "kind": 5,
      "label": "type",
      "sortText": "000001",
      "textEdit": {
        "newText": "!.`type`",
        "range": {
          "end": { "character": 45, "line": 1 },
          "start": { "character": 42, "line": 1 }
        }
      }
    }
    type Person = struct { int id; int `type`; };
    int first(Person*? p) { /* é𝑥 */ return p!.`type`; }
    |}]

let%expect_test "an arrow, with a comment before the member" =
  print_completed
    {|//- /main.clm
type Person = struct { int id; int age; };
int first(Person* p) { return p -> /* years */ ; }
//                                             | age
|};
  [%expect
    {|
    {
      "filterText": "-> /* years */ age",
      "kind": 5,
      "label": "age",
      "sortText": "000001",
      "textEdit": {
        "newText": ". /* years */ age",
        "range": {
          "end": { "character": 47, "line": 1 },
          "start": { "character": 32, "line": 1 }
        }
      }
    }
    type Person = struct { int id; int age; };
    int first(Person* p) { return p . /* years */ age; }
    |}]

let%expect_test "an operator on another line than the member" =
  (* The main edit can only be on the line of the cursor. *)
  print_completed
    {|//- /main.clm
type Person = struct { int id; int age; };
int first(Person*? p) {
    return p-> // years
        ag;
//        | age
}
|};
  [%expect
    {|
    {
      "additionalTextEdits": [
        {
          "newText": "!.",
          "range": {
            "end": { "character": 14, "line": 2 },
            "start": { "character": 12, "line": 2 }
          }
        }
      ],
      "kind": 5,
      "label": "age",
      "sortText": "000001",
      "textEdit": {
        "newText": "age",
        "range": {
          "end": { "character": 10, "line": 3 },
          "start": { "character": 8, "line": 3 }
        }
      }
    }
    type Person = struct { int id; int age; };
    int first(Person*? p) {
        return p!. // years
            age;
    }
    |}]
