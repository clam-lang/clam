open Fixture_queries

let%expect_test "in the body of a functor" =
  check [ Hover; Definition ]
    {|module type Ord {
    type Key;
    int compare(Key a, Key b);
//      ^^^^^^^ def:compare
}

module pick(elem : Ord) {
//     ^^^^ pick def
    elem::Key larger(elem::Key a, elem::Key b) {
//                             ^ def:a
        elem::Key best = a;
//                ^^^^ def:best
//                       ^ a
        if (elem::compare(b, a) > 0) best = b;
//                ^^^^^^^ compare
        return best;
//             ^^^^ best
    }
}
|};
  [%expect
    {|
    pick: module pick(elem : Ord)
    a: Key a
    compare: int compare(Key, Key)
    best: Key best
    |}]

let%expect_test "in a functor that a functor of a parameter makes" =
  check
    [ Hover; Definition; Declaration ]
    {|//- /main.clm
module sigs = #include "sigs";
module coll = #include "coll";
module int_key = #include "int_key";

module use(c : sigs::Makes) {
    module pick = c::outer;
    module a = c::outer(int_key);
}

module u = use(coll);
module picked = u::pick(int_key);
module by_pick = picked::inner(int_key);
module by_module = u::a::inner(int_key);

int f() { return by_pick::count(1) + by_module::count(2); }
//                        ^^^^^ count
//                                              ^^^^^ count
//- /sigs.clm
module type Any { type Key; }

module type Makes {
    module outer(elem : Any) : {
        module inner(other : Any) : { int count(int start); };
//                                        ^^^^^ decl:count
    };
}
//- /coll.clm
module sigs = #include "sigs";

module outer(e : sigs::Any) {
    module inner(o : sigs::Any) {
        int count(int start) { return start; }
//          ^^^^^ def:count
    }
}
//- /int_key.clm
type Key = int;
|};
  [%expect {| count: int count(int) |}]

let%expect_test "in a module of a module with a module type" =
  check [ Hover; Definition ]
    {|//- /main.clm
module type Ord { type Key; }

module type S { module order : Ord; }

module a = #include "a";
module s : S = a;

void f(s::order::Key* k) {}
//        ^^^^^ order
//               ^^^ Key
//- /a.clm
module order = #include "int_ord";
//- /int_ord.clm
type Key = int;
| // def:order
//   ^^^ def:Key
|};
  [%expect {|
    order: module s::order
    Key: type Key;
    |}]

let%expect_test "in what a functor makes" =
  check [ Hover; Definition ]
    {|//- /main.clm
module type Ord { type Key; }

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
//       ^^^^ def:Cell
    module own : Ord = elem;

    int next(Cell* c) { return 1; }
//      ^^^^ def:next
}

module int_ord = #include "int_ord";
module b = cell(int_ord);
//     ^ def:b

int f(b::Cell* c, b::own::Key* k) { return b::next(c) + c.key; }
//    ^ b
//       ^^^^ Cell
//                        ^^^ Key
//                                            ^^^^ next
//- /int_ord.clm
type Key = int;
//   ^^^ def:Key
|};
  [%expect
    {|
    b: module b
    Cell: type Cell = struct {
        int key;
    };
    Key: type Key;
    next: int next(Cell*)
    |}]

let%expect_test "in a functor with a module type, and in what it makes" =
  check [ Hover; Definition ]
    {|//- /main.clm
module type Ord { type Key; }
//                     ^^^ def:Key

module type CellOf {
    type Key;
    type Cell;
    type Pair = struct { Cell* a; };
//       ^^^^ def:Pair

    module order : Ord;

    Cell* first(Pair* pair);
}

module cell(elem : Ord) : CellOf<Key = elem::Key> {
//          ^^^^ def:elem
//                                     ^^^^ elem
//                                           ^^^ Key
    type Key = elem::Key;
    type Cell = struct { Key*? key; };
//       ^^^^ def:Cell

    module order = elem;

    Cell* chosen(Pair* two) { return two.a; }
//               ^^^^ Pair

    Cell* first(Pair* pair) { return chosen(pair); }
//        ^^^^^ def:first
}

module int_ord = #include "int_ord";
module b = cell(int_ord);

b::Cell* f(b::Pair* pair, b::order::Key* k) { return b::first(pair); }
// ^^^^ Cell
//            ^^^^ Pair
//                           ^^^^^ order
//                                  ^^^ order::Key
//                                                      ^^^^^ first
//- /int_ord.clm
type Key = int;
| // def:order
//   ^^^ def:order::Key
|};
  [%expect
    {|
    elem: module elem
    Key: type Key;
    Pair: type Pair = struct {
        Cell* a;
    };
    Cell: type Cell;
    order: module b::order
    order::Key: type Key;
    first: Cell* first(Pair*)
    |}]

let%expect_test "in what the functor of another file makes" =
  check [ Hover; Definition ]
    {|//- /main.clm
module coll = #include "coll";
module int_ord = #include "int_ord";
module b = coll::cell(int_ord);
//     ^ def:b
//         ^^^^ coll
//               ^^^^ cell
//                    ^^^^^^^ int_ord
module other = coll::cell;
//                   ^^^^ cell
module c = other(b::copy);
//         ^^^^^ other
//                  ^^^^ copy
module again = b;
//             ^ b

int f(b::Cell* c, b::own::Key* k) { return b::own::compare(1, 2); }
//       ^^^^ Cell
//                                            ^^^ own
//                                                 ^^^^^^^ compare
int g(b::copy::Key k) { return b::copy::compare(k, 2); }
//       ^^^^ copy
//             ^^^ Key
//                                      ^^^^^^^ compare
//- /coll.clm
module type Ord {
| // def:coll
    type Key;
    int compare(int a, int b);
}

module cell(elem : Ord) {
//     ^^^^ def:cell def:other
    type Cell = struct { elem::Key key; };
//       ^^^^ def:Cell
    module own : Ord = elem;
    module copy = elem;
}
//- /int_ord.clm
type Key = int;
| // def:copy def:int_ord def:own
//   ^^^ def:Key

int compare(int a, int b) { return a - b; }
//  ^^^^^^^ def:compare
|};
  [%expect
    {|
    coll: module coll
    cell: module cell(elem : Ord)
    int_ord: module int_ord
    other: module cell(elem : Ord)
    copy: module b::copy
    b: module b
    Cell: type Cell = struct {
        int key;
    };
    own: module b::own
    compare: int compare(int, int)
    Key: type Key = int;
    |}]

let%expect_test "in what a functor makes in its body" =
  check [ Hover; Definition ]
    {|//- /main.clm
module type Ord { type Key; }

module sorted(elem : Ord) {
    type Set = struct { elem::Key* key; };
//       ^^^ def:Set

    int size(Set* set) { return 1; }
//      ^^^^ def:size
}

module map(elem : Ord) {
    module keys = sorted(elem);
//         ^^^^ def:keys

    int size(keys::Set* k) { return keys::size(k); }
//                 ^^^ Set
//                                        ^^^^ size
}

module int_ord = #include "int_ord";
module a = map(int_ord);

int f(a::keys::Set* o) { return a::keys::size(o); }
//       ^^^^ keys
//             ^^^ Set
//                                 ^^^^ keys
//                                       ^^^^ size
//- /int_ord.clm
type Key = int;
|};
  [%expect
    {|
    Set, which differs:
    //- /main.clm
        int size(keys::Set* k) { return keys::size(k); }
    //                 ^^^ type Set = struct { Key* key; };
    int f(a::keys::Set* o) { return a::keys::size(o); }
    //             ^^^ type Set = struct { int* key; };
    size: int size(Set*)
    keys: module a::keys
    |}]

let%expect_test "in a functor in a functor, and in what it makes" =
  check [ Hover; Definition ]
    {|//- /main.clm
module coll = #include "coll";
module int_ord = #include "int_ord";
module a = coll::outer(int_ord);
module p = a::inner(int_ord);
//            ^^^^^ inner
int main() {
    p::Pair pair = { { 1 }, 2 };
//     ^^^^ Pair
    return p::bump(&pair) + a::own::bump(&pair) + a::count;
//            ^^^^ bump
//                             ^^^ own
//                                  ^^^^ bump
//                                                   ^^^^^ count
}
//- /coll.clm
module type Ord { type Key; }
//                     ^^^ def:Key
module outer(elem : Ord) {
//           ^^^^ def:elem
    type Id = struct { elem::Key key; };
//       ^^ def:Id
    int count = 0;
//      ^^^^^ def:count
    module inner(other : Ord) {
//         ^^^^^ def:inner
//               ^^^^^ def:other
        type Pair = struct { Id id; other::Key value; };
//           ^^^^ def:Pair
//                           ^^ Id
//                                  ^^^^^ other
//                                         ^^^ Key
        int bump(Pair* pair) { return ++count; }
//          ^^^^ def:bump
//                                      ^^^^^ count
    }
    module own = inner(elem);
//         ^^^ def:own
//               ^^^^^ inner
//                     ^^^^ elem
}
//- /int_ord.clm
type Key = int;
|};
  [%expect
    {|
    inner: module inner(other : Ord)
    Pair: type Pair = struct {
        Id id;
        int value;
    };
    bump: int bump(Pair*)
    own: module a::own
    count: int count
    Id: type Id = struct {
        Key key;
    };
    other: module other
    Key: type Key;
    elem: module elem
    |}]

let%expect_test "a functor that a module type declares" =
  check [ Hover; Definition ]
    {|//- /main.clm
module sigs = #include "sigs";
module coll = #include "coll";
module int_ord = #include "int_ord";
module c : sigs::Collections = coll;
module a = c::max(int_ord);
//            ^^^ max

int f(a::Held* h) { return a::max(1, 2); }
//       ^^^^ Held
//                            ^^^ a::max
//- /sigs.clm
module type Ord {
    type Key;
//       ^^^ def:Key
    int compare(Key a, Key b);
}
module type MaxOf {
    type Key;
    type Held;
    Key max(Key a, Key b);
}
module type Collections { module max(elem : Ord) : MaxOf<Key = elem::Key>; }
//                                   ^^^^ def:elem
//                                                             ^^^^ elem
//                                                                   ^^^ Key
//- /coll.clm
module sigs = #include "sigs";
module max(e : sigs::Ord) {
//     ^^^ def:max
    type Key = e::Key;
    type Held = struct { int n; };
//       ^^^^ def:Held
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
//      ^^^ def:a::max
}
//- /int_ord.clm
type Key = int;

int compare(int a, int b) { return a - b; }
|};
  [%expect
    {|
    max: module max(elem : Ord)
    Held: type Held;
    a::max: int max(int, int)
    elem: module elem
    Key: type Key;
    |}]

let%expect_test "a functor of a parameter" =
  check [ Hover; Definition ]
    {|//- /main.clm
module sigs = #include "sigs";
module coll = #include "coll";
module int_ord = #include "int_ord";
module use(c : sigs::Collections) {
    module ints = c::max(int_ord);
//                   ^^^ max
    module pick = c::max;
//                   ^^^ max
    ints::Held* same(ints::Held* held) { return held; }
//        ^^^^ Held
}
module a = use(coll);
module picked = a::pick(int_ord);
//                 ^^^^ pick

int f(a::ints::Held* h) { return a::ints::max(1, 2) + picked::max(3, 4); }
//             ^^^^ Held.2
//                                        ^^^ max.2
//                                                            ^^^ max.2
//- /sigs.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module type MaxOf {
    type Key;
    type Held;
//       ^^^^ def:Held
    Key max(Key a, Key b);
}
module type Collections { module max(elem : Ord) : MaxOf<Key = elem::Key>; }
//                               ^^^ def:max
//- /coll.clm
module sigs = #include "sigs";
module max(e : sigs::Ord) {
//     ^^^ def:pick
    type Key = e::Key;
    type Held = struct { int n; };
//       ^^^^ def:Held.2
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
//      ^^^ def:max.2
}
//- /int_ord.clm
type Key = int;

int compare(int a, int b) { return a - b; }
|};
  [%expect
    {|
    max: module max(elem : Ord)
    Held: type Held;
    pick: module max(elem : Ord)
    Held.2: type Held = struct {
        int n;
    };
    max.2: int max(int, int)
    |}]

let%expect_test "a functor that an interface declares" =
  check
    [ Hover; Declaration; Definition ]
    {|//- /main.clm
module coll = #include "coll";
module int_ord = #include "int_ord";
module b = coll::max(int_ord);
//               ^^^ max

int f(b::Held* h) { return b::max(1, 2); }
//       ^^^^ Held
//                            ^^^ max.2
//- /coll.clmi
module type Ord {
//          ^^^ decl:Ord def:Ord
    type Key;
//       ^^^ decl:Key def:Key
    int compare(Key a, Key b);
//      ^^^^^^^ decl:compare def:compare
}
module type MaxOf {
    type Key;
    type Held;
//       ^^^^ decl:Held
    Key max(Key a, Key b);
//      ^^^ decl:max.2
}
module max(elem : Ord) : MaxOf<Key = elem::Key>;
//     ^^^ decl:max
//         ^^^^ decl:elem def:elem
//                ^^^ Ord
//                                   ^^^^ elem
//                                         ^^^ Key
//- /coll.clm
module int_ord = #include "int_ord";
module max(e : Ord) : MaxOf<Key = e::Key> {
//     ^^^ def:max
//         ^ decl:e def:e
//             ^^^ Ord
//                                ^ e
//                                   ^^^ Key
    type Key = e::Key;
//       ^^^ decl:Key.2 def:Key.2
//             ^ e
    type Held = struct { int n; };
//       ^^^^ def:Held
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
//      ^^^ max.3 decl def def:max.2
//          ^^^ Key.2
//                                    ^^^^^^^ compare
}
module own = max(int_ord);
//           ^^^ max
//- /int_ord.clm
type Key = int;

int compare(int a, int b) { return a - b; }
|};
  [%expect
    {|
    max: module max(elem : Ord)
    Held: type Held;
    max.2: int max(int, int)
    Ord: module type Ord
    elem: module elem
    Key: type Key;
    e: module e
    max.3: Key max(Key, Key)
    Key.2: type Key = e::Key;
    compare: int compare(Key, Key)
    |}]

let%expect_test "a name in a functor hides one of the file" =
  check [ Hover; Definition ]
    {|//- /main.clm
module type Ord {
    type Key;
//       ^^^ def:Key
    int compare(Key a, Key b);
}

module elem = #include "int_ord";
type Cell = int;
//   ^^^^ def:Cell.2
int checks = 7;

module cell(elem : Ord, same : Ord<Key = elem::Key>) {
//          ^^^^ def:copy def:elem
//                                       ^^^^ elem
    type Cell = struct { elem::Key key; };
//       ^^^^ def:Cell
//                       ^^^^ elem
    int checks = 0;
//      ^^^^^^ def:checks
    module copy = elem;
//         ^^^^ copy
    bool holds(Cell* c, copy::Key k) {
//             ^^^^ Cell
//                      ^^^^ copy
//                            ^^^ Key
        checks++;
//      ^^^^^^ checks
        return elem::compare(c.key, k) == 0;
//             ^^^^ elem
    }
}

int after(Cell c) { return c + checks + elem::compare(1, 2); }
//        ^^^^ Cell.2
//                                      ^^^^ elem.2
//- /int_ord.clm
type Key = int;
| // def:elem.2
int compare(int a, int b) { return a - b; }
|};
  [%expect
    {|
    elem: module elem
    copy: module copy
    Cell: type Cell = struct {
        Key key;
    };
    Key: type Key;
    checks: int checks
    Cell.2: type Cell = int;
    elem.2: module int_ord
    |}]

let%expect_test "a functor of a module type, and the code behind it" =
  check
    [ Declaration; Definition ]
    {|//- /sigs.clm
module type Any { type Key; }

module type Boxes { module box(elem : Any) : { int size(elem::Key* key); }; }
//                         ^^^ decl:box decl:lib::boxes::box decl:m::box def:m::box
//- /main.clm
module sigs = #include "sigs";
module lib = #include "lib";
module ints = #include "ints";

module own : sigs::Boxes {
    module box(e : sigs::Any) {
//         ^^^ def:box
        int size(e::Key* key) { return 1; }
    }
}

module again : sigs::Boxes = own;
module theirs : sigs::Boxes = lib::boxes;

module a = again::box(ints);
//                ^^^ box
module b = theirs::box(ints);
//                 ^^^ lib::boxes::box
module c = lib::boxes::box(ints);
//                     ^^^ lib::boxes::box

module use(m : sigs::Boxes) {
    module d = m::box(ints);
//                ^^^ m::box
}
//- /lib.clmi
module sigs = #include "sigs";

module boxes : sigs::Boxes;
//- /lib.clm
module boxes {
    module box(k : sigs::Any) {
//         ^^^ def:lib::boxes::box
        int size(k::Key* key) { return 2; }
    }
}
//- /ints.clm
type Key = int;
|};
  [%expect {| |}]

let%expect_test "what a functor makes with a functor of its parameter" =
  check
    [ Declaration; Definition ]
    {|//- /sigs.clm
module type Any { type Key; }

module type CellOf {
    type Cell;
//       ^^^^ decl:Cell decl:Cell.2
    Cell*? none();
//         ^^^^ decl:none decl:none.2
}

module type Maker {
    module make(elem : Any) : CellOf;
//         ^^^^ decl:make
    int limit();
//      ^^^^^ decl:limit decl:limit.2
}
//- /lib.clmi
module sigs = #include "sigs";

module tools : sigs::Maker;

module apply(m : sigs::Maker, elem : sigs::Any) : {
    module made : sigs::CellOf;
    module same : sigs::Maker;
//         ^^^^ decl:same decl:same.2
};
//- /lib.clm
module tools {
//     ^^^^^ def:same
    module make(e : sigs::Any) {
//         ^^^^ def:make
        type Cell = struct { e::Key key; };
//           ^^^^ def:Cell
        Cell*? none() { return nullptr; }
//             ^^^^ def:none
    }

    int limit() { return 1; }
//      ^^^^^ def:limit
}

module apply(maker : sigs::Maker, e : sigs::Any) {
    module made = maker::make(e);
    module same = maker;
}
//- /main.clm
module sigs = #include "sigs";
module lib = #include "lib";

module keys {
    type Key = int;
}

module local : sigs::Maker {
//     ^^^^^ def:same.2
    module make(e : sigs::Any) {
        type Cell = int;
//           ^^^^ def:Cell.2
        Cell*? none() { return nullptr; }
//             ^^^^ def:none.2
    }

    int limit() { return 2; }
//      ^^^^^ def:limit.2
}

module direct = lib::tools::make(keys);
//                          ^^^^ make
module theirs = lib::apply(lib::tools, keys);
module ours = lib::apply(local, keys);

module twice(m : sigs::Maker) {
    module once = lib::apply(m, keys);
}

module deep = twice(local);
module again = lib::apply(theirs::same, keys);
module four = again::same::make(keys);
//                         ^^^^ make

int main() {
    direct::Cell*? a = direct::none();
//          ^^^^ Cell
//                             ^^^^ none
    theirs::made::Cell*? b = theirs::made::none();
//                ^^^^ Cell
//                                         ^^^^ none
    ours::made::Cell*? c = ours::made::none();
//              ^^^^ Cell.2
//                                     ^^^^ none.2
    deep::once::made::Cell*? d = deep::once::made::none();
//                    ^^^^ Cell.2
//                                                 ^^^^ none.2
    again::made::Cell*? e = again::made::none();
//               ^^^^ Cell
//                                       ^^^^ none
    four::Cell*? f = four::none();
//        ^^^^ Cell
//                         ^^^^ none
    return again::same::limit()
//                ^^^^ same
//                      ^^^^^ limit
        + ours::same::limit()
//              ^^^^ same.2
//                    ^^^^^ limit.2
        + deep::once::same::limit();
//                    ^^^^ same.2
//                          ^^^^^ limit.2
}
|};
  [%expect {| |}]

let%expect_test "functors that lead back to each other through a parameter" =
  check [ Definition ]
    {|//- /sigs.clm
module type Any { type Key; }

module type Sized { int size(); }
//                      ^^^^ def:size

module type CellOf { module part : Sized; }
//                          ^^^^ def:part

module type Maker { module make(elem : Any) : CellOf; }
//- /lib.clmi
module sigs = #include "sigs";

module apply(m : sigs::Maker, e : sigs::Any) : sigs::CellOf;

module first : sigs::Maker;

module second : sigs::Maker;
//- /lib.clm
module other = #include "other";

module apply(m : sigs::Maker, e : sigs::Any) {
    module made = m::make(e);
    module part = made::part;
}

module first {
    module make(e : sigs::Any) {
        module again = apply(other::same, e);
        module part = again::part;
    }
}

module second = other::same;
//- /other.clmi
module sigs = #include "sigs";

module same : sigs::Maker;
//- /other.clm
module lib = #include "lib";
module same = lib::first;
//- /main.clm
module lib = #include "lib";

module keys {
    type Key = int;
}

module start = lib::apply(lib::second, keys);

int main() { return start::part::size(); }
//                         ^^^^ part
//                               ^^^^ size
|};
  [%expect {| |}]

let%expect_test "a second name for a parameter in the body of a functor" =
  check
    [ Declaration; Definition ]
    {|module type Any {
    type Key;
    module type Boxes { int depth; }
    module box : Boxes;
}

module type CellOf { int size(); }
//                       ^^^^ decl:size

module type Maker { module make(elem : Any) : CellOf; }
//                         ^^^^ decl:make

module keys {
//     ^^^^ def:copy
    type Key = int;
//       ^^^ Key decl def
    module type Boxes { int depth; }
//              ^^^^^ Boxes decl def
    module box {
        int depth = 1;
    }
}

module tools : Maker {
    module make(e : Any) {
//         ^^^^ def:make
        int size() { return 1; }
//          ^^^^ def:size
    }
}

module apply(m : Maker, elem : Any) {
    module made = m::make(elem);
    module copy = elem;
//         ^^^^ decl:copy
    module maker = m;
}

module twice(m : Maker) {
    module once = apply(m, keys);
}

module a = apply(tools, keys);
module b = twice(tools);
module direct = tools::make(keys);
//                     ^^^^ make
module again = a::maker::make(a::copy);
//                       ^^^^ make
//                               ^^^^ copy

keys::Key key = 1;
//    ^^^ Key
a::copy::Key other = 2;
// ^^^^ copy
//       ^^^ Key

int main() {
    return a::made::size()
//                  ^^^^ size
        + b::once::made::size()
//                       ^^^^ size
        + direct::size()
//                ^^^^ size
        + again::size()
//               ^^^^ size
        - 4;
}
|};
  [%expect {| |}]

let%expect_test "the declarations of functors" =
  (* `Modules` notes the name of each functor where it declares it, as it
     does for a module. `cell` is declared in `coll.clmi` and defined in
     `coll.clm`, which are one functor. The `make` of `Makes` is declared in
     the module type, and `m::make` goes there. `pick` is another name for
     `cell`, and declares nothing. `wrong` has a body in the interface, which
     is rejected, so its name stands for nothing. A name that ends at the
     cursor comes before a word there that is no name: just after `Ord` in the
     parameters is `Ord`, and not `cell`, just after `Counter` is `Counter`,
     and so it is after `cell` in `pick` and after `Ord` in `order`. *)
  check
    [ Hover; Declaration; Definition ]
    {|//- /coll.clmi
module type Ord { type Key; }
//          ^^^ decl:Ord def:Ord

module type Counter { int count(); }
//          ^^^^^^^ decl:Counter def:Counter

module cell(elem : Ord) : Counter;
//     ^^^^ cell decl
//          ^^^^ elem decl def
//                    | Ord
//                               | Counter

module wrong(elem : Ord) { }
//     ^^^^^ wrong
//                       ^^^ error: functor defined in an interface
//- /coll.clm
module cell(e : Ord) {
//     ^^^^ cell def
//          ^ e decl def
    int count() { return 1; }
}
//- /main.clm
module coll = #include "coll";

module type Makes {
    module make(elem : coll::Ord) : coll::Counter;
//         ^^^^ make decl def
//              ^^^^ elem.2 decl def
    module order : coll::Ord;
//                          | Ord
}

module ints { type Key = int; }

module use(m : Makes) {
//     ^^^ use decl def
//         ^ m decl def
    module made = m::make(ints);
//                   ^^^^ make
}

module own(elem : coll::Ord) {
//     ^^^ own decl def
//         ^^^^ elem.3 decl def
    int count() { return 2; }
}

module pick = coll::cell;
//     ^^^^ cell
//                  ^^^^ cell
//                      | cell
module a = pick(ints);
//         ^^^^ cell
module b = coll::cell(ints);
//               ^^^^ cell
module c = own(ints);
//         ^^^ own

int total() { return a::count() + b::count() + c::count(); }
|};
  [%expect
    {|
    cell: module cell(elem : Ord)
    elem: module elem
    Ord: module type Ord
    Counter: module type Counter
    wrong: nothing
    e: module e
    make: module make(elem : coll::Ord)
    elem.2: module elem
    use: module use(m : Makes)
    m: module m
    own: module own(elem : coll::Ord)
    elem.3: module elem
    |}]

let%expect_test "a functor in the body of a module of another file" =
  (* `inner` is declared in the body of `holder`, in `coll.clm`, and
     `coll::holder::inner` goes there from `main.clm`. *)
  check
    [ Hover; Declaration; Definition ]
    {|//- /coll.clm
module type Ord { type Key; }

module holder {
    module inner(e : Ord) {
//         ^^^^^ inner decl def
//               ^ e decl def
        int count() { return 3; }
    }
}
//- /main.clm
module coll = #include "coll";

module ints { type Key = int; }

module made = coll::holder::inner(ints);
//                          ^^^^^ inner

int total() { return made::count(); }
|};
  [%expect {|
    inner: module inner(e : Ord)
    e: module e
    |}]
