(* The requests of a rename, from the editor to [Semantic.Rename] and back. What
   a rename changes is tested in lib/semantic/test. Here the client asks
   [textDocument/prepareRename] and then [textDocument/rename] at each question,
   in files that are open, saved or only on disk, with text before the names
   that counts differently in bytes and in UTF-16. *)

open Client

let%expect_test "a module type, a parameter and an argument, in three files" =
  (* `sorted.clm` is only on disk, and gets its edit too *)
  check_rename ~new_name:"order"
    {|//- /ord.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b);
//      ^^^^^^^ compare
}
//- /sorted.clm closed
module ord = #include "ord";

module sorted(elem : ord::Ord) {
    int first(elem::Key* keys) { return elem::compare(keys[0], keys[1]); }
//                                            ^^^^^^^ compare
}
//- /main.clm
module ord = #include "ord";
module sorted = #include "sorted";

module ints {
    type Key = int;

    int compare(int a, int b) { return a - b; }
//      ^^^^^^^ compare
}

module words {
    type Key = long;

    int compare(long a, long b) { return (int)(a - b); }
//      ^^^^^^^ words::compare
}

module a = sorted::sorted(ints);

int total(int* keys) {
    return a::first(keys) + ints::compare(1, 2) + words::compare(1, 2);
//                                ^^^^^^^ compare
//                                                       ^^^^^^^ words::compare
}
|}

let%expect_test "a closed file, in a folder that is a symbolic link" =
  (* `/real/other.clm` makes the directory that the link leads to *)
  check_rename ~folders:[ "link" ]
    {|//- /link -> /real
//- /real/other.clm closed
//- /link/shape.clm closed
int area(int side) { return side * side; }
//  ^^^^ area
//- /link/main.clm
module shape = #include "shape";

int twice(int side) { return 2 * shape::area(side); }
//                                      ^^^^ area
|}

let unicode_files =
  {|//- /ord.clmi
/* é𝑥 */ module type Ord { type Key; int compare(Key a, Key b); }
//                                       ^^^^^^^ compare
//- /main.clm
module ord = #include "ord";

module ints {
    type Key = int;

    /* é𝑥 */ int compare(int a, int b) { return a - b; }
//               ^^^^^^^ compare
}

module s : ord::Ord<Key = int> = ints;

/* é𝑥 */ int twice(int n) { return s::compare(n, n); }
//                                    ^^^^^^^ compare
|}

let%expect_test
    "characters are UTF-16 code units, or bytes if the client offers" =
  (* `é` is two bytes and one code unit of UTF-16, and `𝑥` four bytes and
     two, so each `compare` is three characters before where it is in bytes *)
  check_rename unicode_files;
  check_rename ~encoding:Utf_8 unicode_files

let%expect_test "what prepareRename refuses, and what only rename refuses" =
  check_rename
    {|module c = #include "<stdlib.h>";

int positive(int n) {
    return c::abs(n);
//  ^^^^^^ refused: there is no name here to rename
//            ^^^ refused: cannot rename `abs`, which a C header declares
}
|};
  (* prepareRename refuses in `main.clm`, which has an error. From `lib.clm`
     only rename finds it, when it checks the files that include `lib`. *)
  check_rename
    {|//- /lib.clm
int limit = 3;
//  ^^^^^ refused: cannot rename while `main.clm` has errors
//- /main.clm
module lib = #include "lib";

int twice() { return lib::limit * missing; }
//                        ^^^^^ refused: cannot rename while `main.clm` has errors
//                                ^^^^^^^ error: cannot find `missing` in this scope | not found in this scope
|};
  check_rename ~new_name:"int"
    {|int limit = 3;
//  ^^^^^ refused: `int` is a keyword
|}

(* Print the answer to [method_] at the first [word] in the open file [name]:
   a range, the edits of each file, or an error. *)
let ask_at ({ directory; answer_of; _ } : session) ?(params = []) method_
    (name, text) word =
  let offset =
    match String.find ~from:0 word text with
    | Some offset -> offset
    | None -> invalid_arg word
  in
  let answer =
    answer_of method_
      ([
         text_document directory name;
         ("position", protocol_position ~encoding:Utf_16 text offset);
       ]
      @ params)
  in
  match answer with
  | Error error ->
      Format.printf "error %d: %s@."
        (Get.to_int (Get.member "code" error))
        (error_message directory error)
  | Ok (`Assoc [ ("changes", `Assoc files) ]) ->
      List.iter
        (fun (uri, edits) ->
          Get.to_list edits
          |> List.iter (fun edit ->
              Format.printf "%a %s %s@." Path.pp
                (path_of_uri directory (`String uri))
                (show_range (Get.member "range" edit))
                (Get.to_string (Get.member "newText" edit))))
        files
  | Ok range -> print_endline (show_range range)

let lib = ("lib.clm", {|int limit = 3;
|})

let main =
  ( "main.clm",
    {|module lib = #include "lib";

int twice() { return lib::limit * missing; }
|}
  )

let%expect_test "prepareRename gives the range of the name, and rename refuses"
    =
  session ~capabilities:(`Assoc [ prepares_rename ]) @@ fun session ->
  open_file session lib;
  open_file session main;
  ignore (session.received session.open_files);
  ask_at session "textDocument/prepareRename" lib "limit";
  ask_at session "textDocument/prepareRename" lib "int";
  ask_at session "textDocument/rename"
    ~params:[ ("newName", `String "order") ]
    lib "limit";
  [%expect
    {|
    1:5-1:10
    error -32803: there is no name here to rename
    error -32803: cannot rename while `main.clm` has errors
    |}]

let%expect_test "a name in a file that is not open cannot be renamed" =
  session @@ fun session ->
  save session.directory lib;
  ask_at session "textDocument/rename"
    ~params:[ ("newName", `String "order") ]
    lib "limit";
  [%expect {| error -32803: cannot rename in a file that is not open |}]

let%expect_test "an open file is renamed at its text in the editor" =
  (* on disk, `limit` is on the first line of `lib.clm`; in the editor, on the
     third *)
  session @@ fun session ->
  save session.directory lib;
  let lib = ("lib.clm", {|int depth = 1;

int limit = 3;
|}) in
  let main =
    ( "main.clm",
      {|module lib = #include "lib";

int twice() { return lib::limit * 2; }
|}
    )
  in
  open_file session lib;
  open_file session main;
  ignore (session.received session.open_files);
  ask_at session "textDocument/rename"
    ~params:[ ("newName", `String "order") ]
    main "limit";
  [%expect {|
    lib.clm 3:5-3:10 order
    main.clm 3:27-3:32 order
    |}]

let%expect_test "the server offers to prepare a rename to a client that can" =
  capability "renameProvider";
  capability ~capabilities:(`Assoc [ prepares_rename ]) "renameProvider";
  [%expect {|
    true
    {"prepareProvider":true}
    |}]
