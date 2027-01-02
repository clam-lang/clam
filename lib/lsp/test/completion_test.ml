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

let%expect_test "the server asks for a request at a `:`" =
  capability "completionProvider";
  [%expect {| {"triggerCharacters":[":"]} |}]
