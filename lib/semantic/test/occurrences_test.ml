(* Every name of each file through [Occurrences.in_file], with its role and its
   moniker, as fixtures of [Test_fixture] ([Occurrence_checks]): the names of
   one tag have one moniker. *)

open Fixture_queries

let%expect_test
    "every name of a file, with its role, its moniker and its summary" =
  check_occurrences ~summaries:true
    {|//- /shape.clmi
type Point = struct { int x; int y; };
//   ^^^^^ Point def
//                        ^ x def
//                               ^ y def
int sum(Point* p);
//  ^^^ sum decl
//      ^^^^^ Point
//- /shape.clm
int sum(Point* p) { return p.x + p.y; }
| // def:shape
//  ^^^ sum def
//      ^^^^^ Point
//             ^ p local def
//                         ^ p
//                           ^ x
//                               ^ p
//                                 ^ y
//- /main.clm
module shape = #include "shape";
//     ^^^^^ shape

module type Ord {
//          ^^^ Ord def
    type Key;
//       ^^^ Key def def:elem::Key
    int compare(Key m, Key n);
//      ^^^^^^^ compare def def:elem::compare
//              ^^^ Key
//                     ^^^ Key
}

module int_ord {
//     ^^^^^^^ int_ord def
    type Key = int;
//       ^^^ int_ord::Key def

    int compare(int m, int n) { return m - n; }
//      ^^^^^^^ int_ord::compare def
//                  ^ m local def
//                         ^ n local def
//                                     ^ m
//                                         ^ n
}

module cell(elem : Ord) {
//     ^^^^ cell def
//          ^^^^ elem def
//                 ^^^ Ord
    int checks = 0;
//      ^^^^^^ checks def

    int same(elem::Key left, elem::Key right) {
//      ^^^^ same def
//           ^^^^ elem
//                 ^^^ elem::Key local
//                     ^^^^ left local def
//                           ^^^^ elem
//                                 ^^^ elem::Key
//                                     ^^^^^ right local def
        checks++;
//      ^^^^^^ checks
        return elem::compare(left, right);
//             ^^^^ elem
//                   ^^^^^^^ elem::compare local
//                           ^^^^ left
//                                 ^^^^^ right
    }
}

module a = cell(int_ord);
//     ^ a def
//         ^^^^ cell
//              ^^^^^^^ int_ord
module b = cell(int_ord);
//     ^ b def
//         ^^^^ cell
//              ^^^^^^^ int_ord

type Color = enum : int { RED, GREEN };
//   ^^^^^ Color def
//                        ^^^ RED def
//                             ^^^^^ GREEN def

int area(shape::Point* p) {
//  ^^^^ area def
//       ^^^^^ shape
//              ^^^^^ Point
//                     ^ p.2 local def
    auto copy = *p;
//       ^^^^ copy local def
//               ^ p.2
    Color color = GREEN;
//  ^^^^^ Color
//        ^^^^^ color local def
//                ^^^^^ GREEN
    return shape::sum(p) + copy.x + a::checks + b::checks + (color == RED);
//         ^^^^^ shape
//                ^^^ sum
//                    ^ p.2
//                         ^^^^ copy
//                              ^ x
//                                  ^ a
//                                     ^^^^^^ checks
//                                              ^ b
//                                                 ^^^^^^ checks
//                                                           ^^^^^ color
//                                                                    ^^^ RED
}
|};
  [%expect
    {|
    Point: type Point = struct {
        int x;
        int y;
    };
    x: int x
    y: int y
    sum: int sum(Point*)
    p: Point* p
    shape: module shape
    Ord: module type Ord
    Key: type Key;
    compare: int compare(Key, Key)
    int_ord: module int_ord
    int_ord::Key: type Key = int;
    int_ord::compare: int compare(int, int)
    m: int m
    n: int n
    cell: module cell(elem : Ord)
    elem: module elem
    checks: int checks
    same: int same(Key, Key)
    elem::Key: type Key;
    left: Key left
    right: Key right
    elem::compare: int compare(Key, Key)
    a: module a
    b: module b
    Color: type Color = enum : int;
    RED: Color RED = 0
    GREEN: Color GREEN = 1
    area: int area(Point*)
    p.2: Point* p
    copy: Point copy
    color: Color color
    |}]

let%expect_test "the example of docs/internals/semantic.md" =
  check_occurrences
    {|module type Ord { type Key; }
//          ^^^ Ord def
//                     ^^^ Key def def:elem::Key

module cell(elem : Ord) {
//     ^^^^ cell def
//          ^^^^ elem def
//                 ^^^ Ord
    elem::Key keep(elem::Key key) { return key; }
//  ^^^^ elem
//        ^^^ elem::Key local
//            ^^^^ keep def
//                 ^^^^ elem
//                       ^^^ elem::Key
//                           ^^^ key local def
//                                         ^^^ key
}
|};
  [%expect {| |}]

let%expect_test "two modules that only a module type defines are two locals" =
  (* `m::inner` and `n::inner` are both defined by the `inner` of `Has`, and
     are two modules, as are the `Key` in each *)
  check_occurrences
    {|module type Any { type Key; }
//          ^^^ Any def
//                     ^^^ Key def def:m::Key def:n::Key

module type Has { module inner : Any; }
//          ^^^ Has def
//                       ^^^^^ inner def def:m::inner def:n::inner
//                               ^^^ Any

module pair(m : Has, n : Has) {
//     ^^^^ pair def
//          ^ m def
//              ^^^ Has
//                   ^ n def
//                       ^^^ Has
    type First = m::inner::Key;
//       ^^^^^ First def
//               ^ m
//                  ^^^^^ m::inner local
//                         ^^^ m::Key local
    type Second = n::inner::Key;
//       ^^^^^^ Second def
//                ^ n
//                   ^^^^^ n::inner local
//                          ^^^ n::Key local
    type Again = m::inner::Key;
//       ^^^^^ Again def
//               ^ m
//                  ^^^^^ m::inner
//                         ^^^ m::Key
}
|};
  [%expect {| |}]

let%expect_test
    "a module that the body makes from a module of a parameter is its own" =
  (* `alias` is a module of its own, which has the names of `m::inner`
     (SPEC.md, "Functors"), so it is another local. Its name declares it. *)
  check_occurrences
    {|module type Any { type Key; }
//          ^^^ Any def
//                     ^^^ Key def def:m::Key

module type Has { module inner : Any; }
//          ^^^ Has def
//                       ^^^^^ inner def def:alias def:m::inner
//                               ^^^ Any

module pair(m : Has) {
//     ^^^^ pair def
//          ^ m def
//              ^^^ Has
    module alias = m::inner;
//         ^^^^^ alias local decl
//                 ^ m
//                    ^^^^^ m::inner local

    type First = m::inner::Key;
//       ^^^^^ First def
//               ^ m
//                  ^^^^^ m::inner
//                         ^^^ m::Key local
    type Second = alias::Key;
//       ^^^^^^ Second def
//                ^^^^^ alias
//                       ^^^ m::Key
}
|};
  [%expect {| |}]

let%expect_test "an alias in a module type is its target through a parameter" =
  (* `again` is another name for `order` in `Holds`, so `e::again` and
     `e::order` are one local, and so are the `rank` of each. `kept` is a
     module of its own, with the module type `Any`, as `alias` is above *)
  check_occurrences
    {|module type Any {
//          ^^^ Any def
    type Key;
//       ^^^ Key def def:e::Key
    int rank(Key key);
//      ^^^^ rank def def:e::rank
//           ^^^ Key
}

module type Holds {
//          ^^^^^ Holds def
    module order : Any;
//         ^^^^^ order def def:e::order def:kept
//                 ^^^ Any
    module again = order;
//         ^^^^^ order
//                 ^^^^^ order
}

module cell(e : Holds) {
//     ^^^^ cell def
//          ^ e def
//              ^^^^^ Holds
    module kept : Any = e::again;
//         ^^^^ kept local decl
//                ^^^ Any
//                      ^ e
//                         ^^^^^ e::order local
    int difference(e::order::Key key) { return e::again::rank(key) - e::order::rank(key); }
//      ^^^^^^^^^^ difference def
//                 ^ e
//                    ^^^^^ e::order
//                           ^^^ e::Key local
//                               ^^^ key local def
//                                             ^ e
//                                                ^^^^^ e::order
//                                                       ^^^^ e::rank local
//                                                            ^^^ key
//                                                                   ^ e
//                                                                      ^^^^^ e::order
//                                                                             ^^^^ e::rank
//                                                                                  ^^^ key
}
|};
  [%expect {| |}]

let%expect_test "an alias of an alias in a functor inside another functor" =
  (* `third` is `again`, which is `order`, so `e::third` is `e::order` *)
  check_occurrences
    {|module type Any {
//          ^^^ Any def
    type Key;
//       ^^^ Key def def:e::Key
    int rank(Key key);
//      ^^^^ rank def def:e::rank
//           ^^^ Key
}

module type Holds {
//          ^^^^^ Holds def
    module order : Any;
//         ^^^^^ order def def:e::order
//                 ^^^ Any
    module again = order;
//         ^^^^^ order
//                 ^^^^^ order
    module third = again;
//         ^^^^^ order
//                 ^^^^^ order
}

module outer(o : Any) {
//     ^^^^^ outer def
//           ^ o def
//               ^^^ Any
    module inner(e : Holds) {
//         ^^^^^ inner def
//               ^ e def
//                   ^^^^^ Holds
        int difference(e::order::Key key) { return e::third::rank(key) - e::order::rank(key); }
//          ^^^^^^^^^^ difference def
//                     ^ e
//                        ^^^^^ e::order local
//                               ^^^ e::Key local
//                                   ^^^ key local def
//                                                 ^ e
//                                                    ^^^^^ e::order
//                                                           ^^^^ e::rank local
//                                                                ^^^ key
//                                                                       ^ e
//                                                                          ^^^^^ e::order
//                                                                                 ^^^^ e::rank
//                                                                                      ^^^ key
    }
}
|};
  [%expect {| |}]

let%expect_test "two parameters of one module type" =
  (* `a::again` is `a::order`, and `b::again` is `b::order`, but the two
     parameters are two locals *)
  check_occurrences
    {|module type Any {
//          ^^^ Any def
    type Key;
//       ^^^ Key def def:a::Key def:b::Key
    int rank(Key key);
//      ^^^^ rank def def:a::rank def:b::rank
//           ^^^ Key
}

module type Holds {
//          ^^^^^ Holds def
    module order : Any;
//         ^^^^^ order def def:a::order def:b::order
//                 ^^^ Any
    module again = order;
//         ^^^^^ order
//                 ^^^^^ order
}

module pair(a : Holds, b : Holds) {
//     ^^^^ pair def
//          ^ a def
//              ^^^^^ Holds
//                     ^ b def
//                         ^^^^^ Holds
    int first(a::order::Key key) { return a::again::rank(key) - a::order::rank(key); }
//      ^^^^^ first def
//            ^ a
//               ^^^^^ a::order local
//                      ^^^ a::Key local
//                          ^^^ key local def
//                                        ^ a
//                                           ^^^^^ a::order
//                                                  ^^^^ a::rank local
//                                                       ^^^ key
//                                                              ^ a
//                                                                 ^^^^^ a::order
//                                                                        ^^^^ a::rank
//                                                                             ^^^ key
    int second(b::order::Key key) { return b::again::rank(key) - b::order::rank(key); }
//      ^^^^^^ second def
//             ^ b
//                ^^^^^ b::order local
//                       ^^^ b::Key local
//                           ^^^ key_b local def
//                                         ^ b
//                                            ^^^^^ b::order
//                                                   ^^^^ b::rank local
//                                                        ^^^ key_b
//                                                               ^ b
//                                                                  ^^^^^ b::order
//                                                                         ^^^^ b::rank
//                                                                              ^^^ key_b
}
|};
  [%expect {| |}]

let%expect_test "the name of a module that is another name uses that module" =
  (* `same` is `ints` by another name, so its name uses `ints` *)
  check_occurrences
    {|module ints {
//     ^^^^ ints def
    type Key = int;
//       ^^^ Key def
}

module same = ints;
//     ^^^^ ints
//            ^^^^ ints

type Number = same::Key;
//   ^^^^^^ Number def
//            ^^^^ ints
//                  ^^^ Key
|};
  [%expect {| |}]

let%expect_test "another name for a module that the interface declares" =
  (* `inner` is `t` by another name, and `t` is defined by `one.clm`, so each
     name of `t` has the moniker of that file. The `t` of `lib.clm` declares
     the `t` of `lib.clmi`, as it is what defines it *)
  check_occurrences
    {|//- /one.clm
type T = int;
| // def:t
//   ^ T def
//- /lib.clmi
module type Shape { type T; }
//          ^^^^^ Shape def
//                       ^ Shape::T def
module t : Shape;
//     ^ t decl
//         ^^^^^ Shape
module type Holds { module inner = t; }
//          ^^^^^ Holds def
//                         ^^^^^ t
//                                 ^ t
//- /lib.clm
module one = #include "one";
//     ^^^ t
module t = one;
//     ^ t decl
//         ^^^ t
|};
  [%expect {| |}]

let%expect_test "a module type by another name, before its own name" =
  (* `w::Alias` and `o::In` are one module type, which a module has from its
     module type. Both are defined by the `In` of `Outer`, also where
     `w::Alias` comes first. *)
  check_occurrences
    {|module type Outer {
//          ^^^^^ Outer def
    module type In { int get(); }
//              ^^ In def def:w::Alias
//                       ^^^ get def

    module type Wrap { module type Alias = In; }
//              ^^^^ Wrap def def:o::Wrap
//                                 ^^^^^ In
//                                         ^^ In
}

module user(o : Outer, w : o::Wrap, d : w::Alias, i : o::In) {
//     ^^^^ user def
//          ^ o def
//              ^^^^^ Outer
//                     ^ w def
//                         ^ o
//                            ^^^^ o::Wrap local
//                                  ^ d def
//                                      ^ w
//                                         ^^^^^ w::Alias local
//                                                ^ i def
//                                                    ^ o
//                                                       ^^ w::Alias
    int go() { return d::get() + i::get(); }
//      ^^ go def
//                    ^ d
//                       ^^^ d::get local
//                               ^ i
//                                  ^^^ i::get local
}
|};
  [%expect {| |}]

let%expect_test "two folders with a file of one name have two monikers" =
  check_occurrences ~folders:[ "a"; "b" ]
    {|//- /a/x.clm saved
int answer = 42;
//  ^^^^^^ answer def
//- /b/x.clm saved
int answer = 42;
//  ^^^^^^ answer.2 def
|};
  [%expect {| |}]

let%expect_test "a member of a struct that a function declares is global" =
  (* `Pair` is a local of `first`, but its member `left` is known by its place,
     as every member is *)
  check_occurrences
    {|int first() {
//  ^^^^^ first def
    type Pair = struct { int left; int right; };
//       ^^^^ Pair local def
//                           ^^^^ left def
//                                     ^^^^^ right def
    Pair pair = { 1, 2 };
//  ^^^^ Pair
//       ^^^^ pair local def
    return pair.left;
//         ^^^^ pair
//              ^^^^ left
}
|};
  [%expect {| |}]

(* The monikers themselves, as the paths and offsets that an indexer writes,
   for the example of occurrences.mli. The fixtures above show only which
   names have one moniker. *)

let shape_interface =
  {|type Point = struct { int x; int y; };
int sum(Point* p);
|}

let shape = {|int sum(Point* p) {
    return p.x + p.y;
}
|}

let role_to_string : Semantic.Identity.role -> string = function
  | Defines -> "defines"
  | Declares -> "declares"
  | Uses -> "uses"

(* A moniker with its paths from [directory], as an indexer would write them
   from the root of its repository. *)
let moniker_to_string ~directory : Semantic.Moniker.t -> string = function
  | Global places ->
      let directory = Fs.canonicalize directory in
      List.map
        (fun ({ path; start } : Semantic.Identity.place) ->
          Format.asprintf "%a:%d" Path.pp
            (Path.relative_to ~directory path)
            (Source.Offset.to_int start))
        places
      |> String.concat " and "
  | Local number -> Format.asprintf "local %d" number

let print_occurrences ~directory workspace path text =
  (match Semantic.Workspace.analysis workspace path with
  | Ok analysis ->
      List.iter
        (fun diagnostic ->
          print_endline (Source.Diagnostic.to_string diagnostic))
        analysis.diagnostics
  | Error failure -> print_endline failure);
  List.iter
    (fun ({ span; role; moniker; _ } : Semantic.Occurrences.t) ->
      Format.printf "%a %-8s %-8s %s@." Source.Span.pp span
        (Source.Span.text text span)
        (role_to_string role)
        (moniker_to_string ~directory moniker))
    (Semantic.Occurrences.in_file workspace path)

let%expect_test "the example of occurrences.mli" =
  let main =
    {|module shape = #include "shape";

int area(shape::Point* p) {
    auto copy = *p;
    return shape::sum(p) + copy.x;
}
|}
  in
  Fs.with_temporary_directory ~prefix:"occurrences" @@ fun directory ->
  List.iter
    (fun (name, text) -> Fs.write Path.(directory / name) text)
    [
      ("shape.clmi", shape_interface); ("shape.clm", shape); ("main.clm", main);
    ];
  let workspace =
    Semantic.Workspace.make
      ~header_directories:C_compiler.(header_directories clang)
      ~header_cache:(C_headers.Cache.create ())
      ~interface_store:(Interface_artifact.Store.create ())
      ~folders:[ directory ] ~analysed:[] []
  in
  print_occurrences ~directory workspace Path.(directory / "main.clm") main;
  [%expect
    {|
    7..12 shape    uses     shape.clm:0
    38..42 area     defines  main.clm:38
    43..48 shape    uses     shape.clm:0
    50..55 Point    uses     shape.clmi:5
    57..58 p        defines  local 0
    71..75 copy     defines  local 1
    79..80 p        uses     local 0
    93..98 shape    uses     shape.clm:0
    100..103 sum      uses     shape.clm:4
    104..105 p        uses     local 0
    109..113 copy     uses     local 1
    114..115 x        uses     shape.clmi:26
    |}]

let%expect_test "a use at the offset that another file declares the name at" =
  check_occurrences
    {|//- /a.clm
// `Key` starts at the offset of `elem::Key` below...
| // def:a
module type Ord { type Key; }
//          ^^^ Ord def
//                     ^^^ Key def def:elem::Key
//- /main.clm
module a = #include "a";
//     ^ a
module cell(elem : a::Ord) {
//     ^^^^ cell def
//          ^^^^ elem def
//                 ^ a
//                    ^^^ Ord
    type First = elem::Key;
//       ^^^^^ First def
//               ^^^^ elem
//                     ^^^ elem::Key local
    type Second = elem::Key;
//       ^^^^^^ Second def
//                ^^^^ elem
//                      ^^^ elem::Key
}
|};
  [%expect {| |}]
