(* [Name.at], [Name.word_at] and [Name.all], with the names of a fixture of
   [Test_fixture] as the places asked about. *)

open Test_fixture
open Fixture_queries

let pp_referent (analysis : Driver.analysis) ppf : Named.referent -> unit =
  function
  | Symbol symbol -> Format.fprintf ppf "symbol %a" Symbol.pp symbol
  | Module { name; _ } -> Format.fprintf ppf "module %s" name
  | Functor _ -> Format.fprintf ppf "a functor"
  | Module_type { name; _ } -> Format.fprintf ppf "module type %s" name
  | Member { body_id; index } ->
      let name =
        (Option.get (Ty.member_at analysis.structs body_id index)).name
      in
      Format.fprintf ppf "member %s, the %d of its body"
        (Option.value name ~default:"with no name")
        index

type query = Name_at | Same_names | Referent

(* Check [queries] at the questions of [text]: the name that [Name.at] finds at
   each, the names of [Name.all] that are the same thing as that one, and what
   it stands for, with "and no word" where [Name.word_at] finds none. *)
let check queries text =
  with_workspace text @@ fun ({ fixture; _ } as context) ->
  let name_at ({ path; offset } : Name_checks.question) =
    Semantic.Name.at (analysis context path) offset
  in
  let query : query -> Name_checks.query = function
    | Name_at ->
        Name_at
          (fun question ->
            match name_at question with
            | ({ span; _ } : Semantic.Name.t) :: _ ->
                Some ({ path = question.path; span } : Name_checks.place)
            | [] -> None)
    | Same_names ->
        Highlights
          (fun question ->
            match name_at question with
            | [] -> []
            | names ->
                Semantic.Name.all (analysis context question.path)
                |> List.filter_map
                     (fun ({ name; _ } : Semantic.Name.spelled_name) ->
                       if
                         List.exists
                           (fun ({ referent; _ } : Semantic.Name.t) ->
                             Named.same referent name.referent)
                           names
                       then
                         Some
                           ({ path = question.path; span = name.span }
                             : Name_checks.place)
                       else None))
    | Referent ->
        Summaries
          (fun question ->
            match name_at question with
            | [] -> None
            | names ->
                let word =
                  Semantic.Name.word_at
                    (analysis context question.path)
                    question.offset
                in
                Some
                  (Format.asprintf "%a%s"
                     (Format.pp_print_list
                        ~pp_sep:(fun ppf () -> Format.fprintf ppf " and ")
                        (fun ppf ({ referent; _ } : Semantic.Name.t) ->
                          pp_referent
                            (analysis context question.path)
                            ppf referent))
                     names
                     (if Option.is_some word then "" else ", and no word")))
  in
  Name_checks.check fixture ~diagnostics:(diagnostics context)
    (List.map query queries)

let%expect_test "the name at a place, and what it stands for" =
  check [ Name_at; Referent ]
    {|//- /shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
//- /main.clm
module shape = #include "shape";
//     ^^^^^ shape
//             ^^^^^^^^ include

int area(shape::Point* p) {
//              ^^^^^ Point
    auto copy = *p;
//       ^^^^ copy
//           | copy
    return shape::sum(p) + copy.x;
//  | return
//         ^^^^^ shape
//                ^^^ sum
//                              ^ x
}
|};
  [%expect
    {|
    shape: module shape
    include: module shape, and no word
    Point: symbol Point#0
    copy: symbol copy#2
    return: nothing
    sum: symbol sum#1
    x: member x, the 0 of its body
    |}]

let%expect_test
    "only names answer: the `::` of a path gives the name before it, or nothing"
    =
  (* At the first byte of `::` the cursor is just after `shape`, which answers,
     as a cursor just after a name does. The second byte is in the `::` only,
     which is no name. *)
  check [ Name_at; Referent ]
    {|//- /shape.clmi
type Point = struct { int x; int y; };
//- /main.clm
module shape = #include "shape";

int area(shape::Point* p) { return p.x; }
//       ^^^^^ shape
//            | shape
//             | colon
|};
  [%expect {|
    shape: module shape
    colon: nothing
    |}]

let%expect_test "functors, module types and declared members" =
  (* `elem` in `cell` is the parameter, and not the module `elem` of the file;
     `Ord` in `Ord<Key = int>` is the module type, and not the module `s` *)
  check
    [ Name_at; Same_names; Referent ]
    {|module type Ord {
//          ^^^ Ord
    type Key;
//       ^^^ Key
    int compare(Key a, Key b);
//              ^^^ Key
//                     ^^^ Key
}

module int_ord {
    type Key = int;

    int compare(int a, int b) { return a - b; }
}

module elem {
//     ^^^^ elem
    type Key = char;
}

module cell(elem : Ord) {
//     ^^^^ cell
//          ^^^^ param
//                 ^^^ Ord
    type Cell = struct { elem::Key* key; };
//                       ^^^^ param
}

module a = cell(int_ord);
//         ^^^^ cell
module s : Ord<Key = int> = int_ord;
//         ^^^ Ord
//             ^^^ Key

type Point = struct { int x; int y; };
//                        ^ x
|};
  [%expect
    {|
    Ord: module type Ord
    Key: symbol Key#1
    elem: module elem
    cell: a functor
    param: module elem
    x: member x, the 0 of its body
    |}]

let%expect_test "a name that stands for nothing is none" =
  check [ Name_at; Referent ]
    {|int f() { return missing; }
//               | missing
//               ^^^^^^^ error: cannot find `missing` in this scope
|};
  [%expect {|
missing: nothing
|}]

let%expect_test "the names that a using brings in" =
  check [ Name_at; Referent ]
    {|//- /shape.clm
module type Ord { type Key; }
int limit = 3;
module inner { int depth = 1; }
//- /main.clm
module shape = #include "shape";
using shape::{limit};
//            ^^^^^ limit
using shape::inner;
//           ^^^^^ inner
using shape::Ord;
//           ^^^ Ord

int twice() { return limit + inner::depth; }
|};
  [%expect
    {|
    limit: symbol limit#0
    inner: module inner
    Ord: module type Ord
    |}]

let%expect_test "a name that a using brings in as an entity and a module" =
  check [ Name_at; Referent ]
    {|//- /lib.clm
int inner = 3;
module inner { int depth = 1; }
//- /main.clm
module lib = #include "lib";
using lib::inner;
//         ^^^^^ both

int twice() { return inner + inner::depth; }
//                   ^^^^^ variable
//                           ^^^^^ module
|};
  [%expect
    {|
    both: symbol inner#0 and module inner
    variable: symbol inner#0
    module: module inner
    |}]
