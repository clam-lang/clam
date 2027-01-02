(* [Rename.at], at the names of a fixture of [Test_fixture]: the names of each
   tag are what a rename of any of them changes, in every file. *)

open Test_fixture
open Fixture_queries

let check ?folders ?(new_name = "renamed") text =
  with_workspace ?folders text
  @@ fun ({ fixture; directory; workspace } as context) ->
  let relative path = Path.relative_to ~directory path in
  let rename ({ path; offset } : Marks.point) : Rename_checks.answer =
    match
      Semantic.Rename.at workspace (Path.join directory path) offset ~new_name
    with
    | Ok files ->
        Renamed
          (List.concat_map
             (fun ({ path; spans; text = _ } : Semantic.Rename.file_edits) ->
               List.map
                 (fun span : Marks.place -> { path = relative path; span })
                 spans)
             files)
    | Error refusal ->
        let directory = Format.asprintf "%a/" Path.pp directory in
        Refused
          (Semantic.Rename.refusal_message refusal
          |> String.split_on_char '`'
          |> List.map (fun part ->
              if String.starts_with ~prefix:directory part then
                String.drop (String.length directory) part
              else part)
          |> String.concat "`")
  in
  Rename_checks.check fixture ~diagnostics:(diagnostics context) rename

let%expect_test "a module type, a parameter and an argument, in three files" =
  check
    {|//- /ord.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b);
//      ^^^^^^^ compare
}
//- /sorted.clm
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
|};
  [%expect {| |}]

let%expect_test "a module given a module type, and its code" =
  (* `s` is matched against `Ord`, and its code is `ints` *)
  check
    {|//- /main.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
//      ^^^^^^^ compare
}

module ints {
    type Key = int;

    int compare(int a, int b) { return a - b; }
//      ^^^^^^^ compare
}

module s : Ord<Key = int> = ints;

int twice(int n) { return s::compare(n, n) + ints::compare(n, n); }
//                           ^^^^^^^ compare
//                                                 ^^^^^^^ compare
|};
  [%expect {| |}]

let%expect_test "a module given a module type in the body of a functor" =
  (* `own` is matched against `Ord` and made from the parameter, so the
     `compare` of `Ord` is renamed once *)
  check
    {|//- /main.clm
module type Ord {
    type Key;
    int compare(Key* a, Key* b);
//      ^^^^^^^ compare
}

module keep(elem : Ord) {
    module own : Ord = elem;

    int same(own::Key* a, elem::Key* b) { return own::compare(a, a) + elem::compare(b, b); }
//                                                    ^^^^^^^ compare
//                                                                          ^^^^^^^ compare
}
|};
  [%expect {| |}]

let%expect_test "what an application makes, matched against another module type"
    =
  (* `b` is what `cell` makes, and is then matched against `Sized`, so the
     `size` of `Sized` is renamed with that of `CellOf` *)
  check
    {|//- /main.clm
module type Any { type Key; }

module type CellOf {
    int size();
//      ^^^^ size
}

module type Sized {
    int size();
//      ^^^^ size
}

module cell(elem : Any) : CellOf {
    int size() { return 1; }
//      ^^^^ size
}

module ints { type Key = int; }

module b = cell(ints);
module sized : Sized = b;

module other : Sized {
    int size() { return b::size() + sized::size(); }
//      ^^^^ size
//                         ^^^^ size
//                                         ^^^^ size
}
|};
  [%expect {| |}]

let%expect_test "a functor in a module type" =
  check
    {|//- /main.clm
module type Any { type Key; }

module type CellOf { int size(); }

module type Maker {
    module make(elem : Any) : CellOf;
//         ^^^^ make
}

module keys { type Key = int; }

module tools : Maker {
    module make(e : Any) {
//         ^^^^ make
        int size() { return 1; }
    }
}

module apply(m : Maker, elem : Any) {
    module made = m::make(elem);
//                   ^^^^ make
}

module a = apply(tools, keys);

int main() { return a::made::size() - 1; }
|};
  [%expect {| |}]

let%expect_test "a module of the interface that the code defines by an alias" =
  (* Renaming `s` changes its names in `lib.clm` and `main.clm`, which stand
     for `shape`, but not `shape` *)
  check
    {|//- /shape.clm
type T = int;
//- /lib.clmi
module type Shape { type T; }

module s : Shape;
//     ^ s
//- /lib.clm
module shape = #include "shape";
//     ^^^^^ shape

module s = shape;
//     ^ s
//         ^^^^^ shape

s::T first = 1;
^ // s
shape::T second = 2;
^^^^^ // shape
//- /main.clm
module lib = #include "lib";

int count(lib::s::T* third) { return 0; }
//             ^ s
|};
  [%expect {| |}]

let%expect_test "two aliases spelled alike" =
  (* Each `t` is bound in its own file, though both stand for `s`. `again` is
     renamed without `cell` *)
  check
    {|//- /one.clm
module type Any { type Key; }

module s : Any<Key = int> { type Key = int; }
//     ^ s

module t = s;
//     ^ t
//         ^ s

t::Key first = 1;
^ // t

module cell(elem : Any) { type Key = elem::Key; }
//     ^^^^ cell

module again = cell;
//     ^^^^^ again
//             ^^^^ cell

module a = again(s);
//         ^^^^^ again
//               ^ s
//- /two.clm
module one = #include "one";

module t = one::s;
//     ^ t.2
//              ^ s

t::Key second = 2;
^ // t.2
|};
  [%expect {| |}]

let%expect_test "a module matched against two module types" =
  (* Renaming the `compare` of `Ord` renames that of `ints`, and so that of
     `Cmp`, which `ints` is matched against too *)
  check
    {|//- /main.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
//      ^^^^^^^ compare
}

module type Cmp {
    int compare(int a, int b);
//      ^^^^^^^ compare
}

module ints {
    type Key = int;

    int compare(int a, int b) { return a - b; }
//      ^^^^^^^ compare
}

module x : Ord = ints;
module y : Cmp = ints;

module longs : Cmp {
    int compare(int a, int b) { return b - a; }
//      ^^^^^^^ compare
}
|};
  [%expect {| |}]

let%expect_test "what a rename refuses" =
  check
    {|//- /main.clm
module c = #include "<stdlib.h>";

module type Pairs {
    type Pair = struct { int first; int second; };
//                           ^^^^^ refused: cannot rename `first`, a member of a struct that a module type declares
}

int positive(int n) {
    return c::abs(n);
//  ^^^^^^ refused: there is no name here to rename
//            ^^^ refused: cannot rename `abs`, which a C header declares
}

size_t count = 0;
// ^^^ refused: cannot rename `size_t`, which the compiler declares
|};
  [%expect {| |}]

let%expect_test "a file with errors" =
  check
    {|//- /lib.clm
int limit = 3;
//  ^^^^^ refused: cannot rename while `main.clm` has errors
//- /main.clm
module lib = #include "lib";

int twice() { return lib::limit * missing; }
//                                ^^^^^^^ error: cannot find `missing` in this scope
|};
  [%expect {| |}]

let%expect_test "a declaration outside of the workspace" =
  check ~folders:[ "app" ]
    {|//- /lib/shape.clm closed
int limit = 3;
//- /app/main.clm saved
module shape = #include "../lib/shape";

int twice() { return shape::limit * 2; }
//                          ^^^^^ refused: cannot rename `limit`, which the module `lib/shape` declares outside the workspace
|};
  [%expect {| |}]

let%expect_test "the new name" =
  let rename_to new_name ~label =
    check ~new_name
      (Format.asprintf {|//- /main.clm
int limit = 3;
//  ^^^^^ %s
|} label)
  in
  rename_to "order" ~label:"limit";
  rename_to "int" ~label:"refused: `int` is a keyword";
  rename_to "module" ~label:"refused: `module` is a keyword";
  rename_to "1x" ~label:"refused: `1x` is not an identifier";
  rename_to "a b" ~label:"refused: `a b` is not an identifier";
  rename_to "`x`" ~label:"refused: ``x`` is not an identifier";
  rename_to "" ~label:"refused: `` is not an identifier";
  [%expect {| |}]

let%expect_test "the names that a using brings in" =
  check
    {|//- /lib.clm
int limit = 3;
//  ^^^^^ limit
module inner { int depth = 1; }
//     ^^^^^ inner
//- /main.clm
module lib = #include "lib";
using lib::{limit};
//          ^^^^^ limit
using lib::inner;
//         ^^^^^ inner
using module lib;

int twice() { return limit * 2 + inner::depth; }
//                   ^^^^^ limit
//                               ^^^^^ inner
|};
  [%expect {| |}]

let%expect_test "a name that a using brings in as an entity and a module" =
  (* the `inner` of the `using` stands for both, so neither is renamed *)
  check
    {|//- /lib.clm
int inner = 3;
//  ^^^^^ refused: cannot rename `inner`: a `using` in `main.clm` also brings in the module `inner`
module inner { int depth = 1; }
//     ^^^^^ refused: cannot rename `inner`: a `using` in `main.clm` also brings in the entity `inner`
//- /main.clm
module lib = #include "lib";
using lib::inner;
//         ^^^^^ refused: cannot rename `inner`: a `using` in `main.clm` also brings in the module `inner`

int twice() { return inner + inner::depth; }
//                   ^^^^^ refused: cannot rename `inner`: a `using` in `main.clm` also brings in the module `inner`
//                           ^^^^^ refused: cannot rename `inner`: a `using` in `main.clm` also brings in the entity `inner`
|};
  [%expect {| |}]

let%expect_test "a name that a using brings in as an entity and a module type" =
  check
    {|//- /lib.clm
int Ord = 3;
//  ^^^ refused: cannot rename `Ord`: a `using` in `main.clm` also brings in the module type `Ord`
module type Ord { type Key; }
//          ^^^ refused: cannot rename `Ord`: a `using` in `main.clm` also brings in the entity `Ord`
//- /main.clm
module lib = #include "lib";
using lib::Ord;

module ints { type Key = int; }

module s : Ord = ints;

int twice() { return Ord * 2; }
|};
  [%expect {| |}]

let%expect_test "what two applications make, a member and a module type" =
  (* `a::checks` and `b::checks` are the `checks` of the body of `cell`, and
     `Any` is renamed where it is bound, with the `Any` of `module type Again =
     Any;` and not `Again` *)
  check
    {|//- /shape.clm
type Point = struct { int x; int y; };
//                        ^ x

module type Any { type Key; }
//          ^^^ Any
//- /main.clm
module shape = #include "shape";

module type Again = shape::Any;
//          ^^^^^ Again
//                         ^^^ Any

module cell(elem : shape::Any) {
//                        ^^^ Any
    int checks = 0;
//      ^^^^^^ checks
}

module ints { type Key = int; }

module a = cell(ints);
module b = cell(ints);

module boxes {
    type Box = struct { int depth; };
//                          ^^^^^ depth
}

int total(shape::Point p, boxes::Box box) { return a::checks + b::checks + p.x + box.depth; }
//                                                    ^^^^^^ checks
//                                                                ^^^^^^ checks
//                                                                           ^ x
//                                                                                   ^^^^^ depth
|};
  [%expect {| |}]

let%expect_test "a module that a module type declares, and its code an alias" =
  check
    {|//- /main.clm
module type Ord {
    type Key;

    int compare(Key* a, Key* b);
//      ^^^^^^^ compare
}

module type Holder { module m : Ord; }

module ints {
    type Key = int;

    int compare(int* a, int* b) { return *a - *b; }
//      ^^^^^^^ compare
}

module impl { module m = ints; }

module h : Holder = impl;

int f(h::m::Key* k, int* i) { return h::m::compare(k, k) + impl::m::compare(i, i); }
//                                         ^^^^^^^ compare
//                                                                  ^^^^^^^ compare
|};
  [%expect {| |}]

let%expect_test "what prepare refuses, from the name and its file" =
  (* `limit` in `lib.clm` can go on, as only [at] checks `main.clm`, which has
     an error *)
  let text =
    {|//- /lib.clm
module c = #include "<stdlib.h>";

int limit = 3;

int positive(int n) { return c::abs(n); }
//- /main.clm
module lib = #include "lib";

int twice() { return lib::limit * missing; }
|}
  in
  with_workspace text @@ fun { fixture; directory; workspace } ->
  let prepare name word =
    let text =
      (List.find
         (fun (file : Test_fixture.Fixture.file) ->
           Path.equal file.path (Path.of_string name))
         fixture.files)
        .text
    in
    let offset =
      match String.find ~from:0 word text with
      | Some offset -> Source.Offset.of_int offset
      | None -> invalid_arg word
    in
    match
      Semantic.Rename.prepare workspace
        (Path.join directory (Path.of_string name))
        offset
    with
    | Ok { start; stop } ->
        Format.printf "%s %s: %d..%d@." name word
          (Source.Offset.to_int start)
          (Source.Offset.to_int stop)
    | Error refusal ->
        Format.printf "%s %s: %s@." name word
          (Semantic.Rename.refusal_message refusal
          |> String.replace_all
               ~sub:(Format.asprintf "%a/" Path.pp directory)
               ~by:"")
  in
  prepare "lib.clm" "limit";
  prepare "lib.clm" "module";
  prepare "lib.clm" "abs";
  prepare "main.clm" "limit";
  [%expect
    {|
    lib.clm limit: 39..44
    lib.clm module: there is no name here to rename
    lib.clm abs: cannot rename `abs`, which a C header declares
    main.clm limit: cannot rename while `main.clm` has errors
    |}]
