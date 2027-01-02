(* The names in an artifact refer to another file by its id, and do not contain
   it. So they are as large with a small `big.clm` as with a large one, and the
   last file of a chain of includes has as many as the second. *)

(* The words of the names of each file that a check of [root] reads, by the name
   of the file. *)
let words_of_names ~root files =
  let found =
    Interface_store_test.analyse ~options:Interface_store_test.options ~root
      ~header_cache:(C_headers.Cache.create ())
      ~interface_store:(Interface_artifact.Store.create ())
      files
  in
  match found with
  | Error failure -> failwith failure
  | Ok { files; diagnostics; _ } ->
      List.iter (Format.printf "%a@." Source.Diagnostic.pp) diagnostics;
      files
      |> List.map (fun (file : Driver.file) ->
          (Path.to_string file.path, Obj.reachable_words (Obj.repr file.names)))
      |> String.Map.of_list

let%expect_test "the last file of a chain is as large as the second" =
  let name i = Format.asprintf "m%02d" i in
  let last = 40 in
  let file i =
    let include_ =
      if i = 0 then ""
      else Format.asprintf "module before = #include \"%s\";\n" (name (i - 1))
    in
    (name i ^ ".clm", include_ ^ "type Point = struct { int x; int y; };\n")
  in
  let words =
    words_of_names ~root:(name last ^ ".clm") (List.init (last + 1) file)
  in
  let words_of i = String.Map.find (name i ^ ".clm") words in
  Format.printf "%d files, last - second = %d words@."
    (String.Map.cardinal words)
    (words_of last - words_of 1);
  [%expect {| 41 files, last - second = 0 words |}]

(* `big.clm`, with [structs] structs in it. *)
let big ~structs =
  let struct_ = Format.asprintf "type T%d = struct { int x; };\n" in
  ( "big.clm",
    "type Key = int;\n\nmodule type S {\n    type Item;\n}\n\n"
    ^ String.concat "" (List.init structs struct_) )

let lib =
  ( "lib.clm",
    {|module type Any {
    type Key;
}

module id(elem : Any) {
    module same = elem;
}
|}
  )

(* How many words the names of `user.clm`, which has [text], grow by when what
   it includes goes from 2 structs to 202. [including ~structs] makes that, and
   gives the files of Clam in it. *)
let print_growth_of ~including text =
  let words structs =
    words_of_names ~root:"user.clm"
      (including ~structs @ [ lib; ("user.clm", text) ])
    |> String.Map.find "user.clm"
  in
  Format.printf "%d words@." (words 202 - words 2)

(* The growth with `big.clm`. *)
let print_growth = print_growth_of ~including:(fun ~structs -> [ big ~structs ])

(* The growth with a C header, `big.h`. Clang reads it, so it is on the disk. *)
let print_header_growth =
  print_growth_of ~including:(fun ~structs ->
      let struct_ = Format.asprintf "struct T%d { int x; };\n" in
      let typedef i = Format.asprintf "typedef struct T%d U%d;\n" i i in
      Fs.write (Path.of_string "big.h")
        ("typedef int Key;\n"
        ^ String.concat "" (List.init structs struct_)
        ^ String.concat "" (List.init structs typedef));
      [])

let%expect_test "a file that includes a larger one is not larger" =
  print_growth {|module big = #include "big";
|};
  [%expect {| 0 words |}]

let%expect_test "what a `using` opens is not in the file" =
  print_growth {|module big = #include "big";

using module big;
|};
  [%expect {| 0 words |}]

let%expect_test "a module type of a file is there without the file" =
  print_growth {|module big = #include "big";

module type Mine = big::S;
|};
  [%expect {| 0 words |}]

let%expect_test "the argument of a functor is not in the file" =
  print_growth
    {|module big = #include "big";
module lib = #include "lib";

module made = lib::id(big);
|};
  [%expect {| 0 words |}]

let%expect_test "another name for a file does not contain it" =
  print_growth {|module big = #include "big";

module again = big;
|};
  [%expect {| 0 words |}]

let%expect_test "a file that a module type names has an instance there" =
  print_growth
    {|module big = #include "big";

module type Mine {
    module b = big;
}
|};
  [%expect {| 5000 words |}]

let%expect_test "a name that a `using` takes from a file does not contain it" =
  print_growth {|module big = #include "big";

using big::Key;
using big::S;
|};
  [%expect {| 0 words |}]

let%expect_test "a file that is given a module type is not in the file" =
  print_growth
    {|module big = #include "big";
module lib = #include "lib";

module m : lib::Any = big;
|};
  [%expect {| 0 words |}]

let%expect_test
    "a file that the body of a functor includes is not in what it makes" =
  print_growth
    {|module lib = #include "lib";
module big = #include "big";

module f(e : lib::Any) {
    module b = #include "big";
    type K = e::Key;
}

module a = f(big);
module c = a::b;
module d = f(c);
|};
  [%expect {| 0 words |}]

let%expect_test "a file behind an alias in an argument is not in the file" =
  print_growth
    {|module big = #include "big";
module lib = #include "lib";

module inner {
    module b = big;
    type Key = b::Key;
}

module made = lib::id(inner);
module again = made::same;
module third = lib::id(again);
|};
  [%expect {| 0 words |}]

let%expect_test "a file that is given for a declared module is not in the file"
    =
  print_growth
    {|module big = #include "big";
module lib = #include "lib";

module type Holds {
    module b : lib::Any;
}

module inner {
    module b = big;
}

module m : Holds = inner;

module n : Holds {
    module b = big;
}
|};
  [%expect {| 0 words |}]

let%expect_test
    "a file that a functor of a parameter is applied to is not in the file" =
  print_growth
    {|module big = #include "big";
module lib = #include "lib";

module type Same {
    module same : lib::Any;
}

module type Ids {
    module id(x : lib::Any) : Same;
}

module twice(e : lib::Any, f : Ids) {
    module made = f::id(e);
}

module t = twice(big, lib);
|};
  [%expect {| 0 words |}]

let%expect_test "a file that includes a larger C header is not larger" =
  print_header_growth {|module big = #include "big.h";
|};
  [%expect {| 0 words |}]

let%expect_test "what a `using` opens of a C header is not in the file" =
  print_header_growth {|module big = #include "big.h";

using module big;
|};
  [%expect {| 0 words |}]

let%expect_test "a name of a C header does not contain the header" =
  print_header_growth {|module big = #include "big.h";

using big::Key;
|};
  [%expect {| 0 words |}]

let%expect_test "another name for a C header does not contain it" =
  print_header_growth {|module big = #include "big.h";

module again = big;
|};
  [%expect {| 0 words |}]

let%expect_test "a C header that is given for a parameter is not in the file" =
  print_header_growth
    {|module big = #include "big.h";
module lib = #include "lib";

module made = lib::id(big);
|};
  [%expect {| 0 words |}]

let%expect_test "a C header that is given a module type is not in the file" =
  print_header_growth
    {|module big = #include "big.h";
module lib = #include "lib";

module m : lib::Any = big;
|};
  [%expect {| 0 words |}]

(* As with a file of Clam. *)
let%expect_test "a C header that a module type names has an instance there" =
  print_header_growth
    {|module big = #include "big.h";

module type Mine {
    module b = big;
}
|};
  [%expect {| 24400 words |}]
