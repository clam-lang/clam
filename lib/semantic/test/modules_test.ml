open Fixture_queries

let%expect_test "a module with a module type, and what is in it" =
  check
    [ Hover; Declaration; Definition ]
    {|//- /main.clm
module type Ord {
    type Key;
//       ^^^ Key decl def decl:s::Key
    int compare(Key a, Key b);
//      ^^^^^^^ decl:compare
}

module int_ord = #include "int_ord";
module s : Ord = int_ord;
//     ^ decl:s
module ints : Ord<Key = int> = int_ord;
//     ^^^^ decl:ints

int f(s::Key* k) { return ints::compare(1, 2); }
//    ^ s
//       ^^^ s::Key
//                        ^^^^ ints
//                              ^^^^^^^ compare

module cell(elem : Ord) {
//          ^^^^ decl:elem def:elem
    int g(elem::Key* k) { return 0; }
//        ^^^^ elem
//              ^^^ Key
}
//- /int_ord.clm
type Key = int;
| // def:ints def:s
//   ^^^ def:s::Key
int compare(int a, int b) { return a - b; }
//  ^^^^^^^ def:compare
|};
  [%expect
    {|
    Key: type Key;
    s: module s
    s::Key: type Key;
    ints: module ints
    compare: int compare(int, int)
    elem: module elem
    |}]

let%expect_test "a module type, where a module is given one" =
  check [ Hover; Definition ]
    {|//- /ord.clm
module type Ord {
| // def:ord
//          ^^^ def:Ord
    type Key;
//       ^^^ def:Key
    int compare(Key* a, Key* b);
    module type Step { int by; }
//              ^^^^ def:Step
}
//- /main.clm
module ord = #include "ord";

module type Counter {
//          ^^^^^^^ Counter def def:Again
    type T;
//       ^ def:T
    int next(T* t);
//           ^ T
}

module type Again = Counter;
//          ^^^^^ Again
//                  ^^^^^^^ Counter
module type Ints = ord::Ord<Key = int>;
//          ^^^^ Ints def
//                 ^^^ ord
//                      ^^^ Ord
//                          ^^^ Key
//                                ^^^ int

module one : Counter {
//     ^^^ def:one
//           ^^^^^^^ Counter
    type T = int;
//       ^ def:one::T

    int next(T* t) { return *t; }
}

module two : Again = one;
//           ^^^^^ Again
module three : Counter<T = one::T> = one;
//             ^^^^^^^ Counter
//                     ^ T
//                         ^^^ one
//                              ^ one::T

module box(elem : ord::Ord, ints : Ints) {
//         ^^^^ def:elem
//                     ^^^ Ord
//                                 ^^^^ Ints
    module type Held {
//              ^^^^ Held def
        type Item;
//           ^^^^ Item def
        Item* item(elem::Key* key);
    }

    module inner : Held<Item = elem::Key> {
//                 ^^^^ Held
//                      ^^^^ Item
//                             ^^^^ elem
//                                   ^^^ Key
        type Item = elem::Key;

        Item* item(elem::Key* key) { return key; }
    }

    module step : elem::Step {
//                      ^^^^ Step
        int by = 1;
    }
}

module type Outer {
    module type In { type Id; }
//              ^^ def:In
    module deep : In;
//                ^^ In
}
|};
  [%expect
    {|
    Counter: module type Counter
    T: type T;
    Again: module type Counter
    Ints: module type Ints
    ord: module ord
    Ord: module type Ord
    Key: type Key;
    int: nothing
    one: module one
    one::T: type T;
    Held: module type Held
    Item: type Item;
    elem: module elem
    Step: module type Step
    In: module type In
    |}]

let%expect_test "a module that a module type declares" =
  check [ Hover; Definition ]
    {|module type Any { type Key; }

module type Has {
    module inner : Any;
//  ^^^^^^ module
//         ^^^^^ inner def def:module
    module both : { module deep : Any; };
//         ^^^^ both def
//                         ^^^^ deep def
    inner::Key first();
//  ^^^^^ inner
}

module cell(elem : Has) {
    module copy = elem::inner;
//                      ^^^^^ inner
}
|};
  [%expect
    {|
    module: module inner
    inner, which differs:
        module inner : Any;
    //         ^^^^^ module inner
        inner::Key first();
    //  ^^^^^ module inner
        module copy = elem::inner;
    //                      ^^^^^ module elem::inner
    both: module both
    deep: module deep
    |}]

let%expect_test "a second name of a module in what functors make" =
  check
    [ Hover; Definition; Declaration ]
    {|module type Any {
    type Key;
    int size();
//      ^^^^ decl:keys::size
}

module type Has {
    module inner : Any;
//  ^^^^^^ module
//         ^^^^^ decl:elem::inner decl:i::whole::inner decl:module def:elem::inner def:module
    type Tag;
}

module keys {
//     ^^^^ def:w::in::copy def:s::copy def:t::first
    type Key = int;
//       ^^^ decl:keys::Key def:keys::Key
    int size() { return 4; }
//      ^^^^ def:keys::size
}

module has {
//     ^^^ def:i::whole
    module inner {
//         ^^^^^ def:i::copy def:i::whole::inner def:second
        type Key = long;
//           ^^^ decl:has::inner::Key def:has::inner::Key
        int size() { return 8; }
    }
    type Tag = char;
//       ^^^ decl:Tag def:Tag
}

module sealed(elem : Any) {
//            ^^^^ def:copy
    module copy : Any = elem;
//         ^^^^ copy decl decl:s::copy
}

module of_inner(elem : Has) {
//              ^^^^ def:whole
    module copy = elem::inner;
//         ^^^^ decl:i::copy
//                      ^^^^^ elem::inner
    module whole = elem;
//         ^^^^^ whole decl decl:i::whole
}

module wrap(elem : Any) {
    module in {
//         ^^ decl:in def:in
        module copy = elem;
//             ^^^^ decl:w::in::copy decl:ww::in::copy
    }
    type Key = elem::Key;
//       ^^^ decl:wrap::Key def:wrap::Key
    int size() { return elem::size() + 1; }
//      ^^^^ decl:wrap::size def:wrap::size
}

module two(left : Any, right : Any) {
//                     ^^^^^ decl:right def:right
    module first = left;
//         ^^^^^ decl:t::first decl:tt::first
    module second = right;
//         ^^^^^^ decl:second
//                  ^^^^^ right
}

module s = sealed(keys);
module i = of_inner(has);
module w = wrap(keys);
//     ^ def:ww::in::copy def:tt::first
module ww = wrap(w);
module t = two(keys, has::inner);
module tt = two(w, i::copy);

int main() {
    i::copy::Key a = 0;
//     ^^^^ i::copy
//           ^^^ has::inner::Key
    i::whole::inner::Key b = 0;
//     ^^^^^ i::whole
//            ^^^^^ i::whole::inner
//                   ^^^ has::inner::Key
    i::whole::Tag c = 0;
//     ^^^^^ i::whole
//            ^^^ Tag
    w::in::copy::Key d = 0;
//     ^^ in
//         ^^^^ w::in::copy
//               ^^^ keys::Key
    ww::in::copy::Key e = 0;
//          ^^^^ ww::in::copy
//                ^^^ wrap::Key
    ww::Key f = 0;
//      ^^^ wrap::Key
    t::first::Key m = 0;
//     ^^^^^ t::first
//            ^^^ keys::Key
    t::second::Key n = 0;
//     ^^^^^^ second
//             ^^^ has::inner::Key
    tt::first::Key o = 0;
//      ^^^^^ tt::first
//             ^^^ wrap::Key
    tt::second::Key p = 0;
//      ^^^^^^ second
//              ^^^ has::inner::Key
    return (int)(a + b + c + d + e + f + m + n + o + p)
        + s::copy::size()
//           ^^^^ s::copy
//                 ^^^^ keys::size
        + tt::first::size()
//                   ^^^^ wrap::size
        + tt::second::size();
}
|};
  [%expect
    {|
    module: module inner
    copy: module copy
    elem::inner: module elem::inner
    whole: module whole
    right: module right
    i::copy: module i::copy
    has::inner::Key: type Key = long;
    i::whole: module i::whole
    i::whole::inner: module i::whole::inner
    Tag: type Tag = char;
    in: module w::in
    w::in::copy: module w::in::copy
    keys::Key: type Key = int;
    ww::in::copy: module ww::in::copy
    wrap::Key: type Key = int;
    t::first: module t::first
    second, which differs:
        t::second::Key n = 0;
    //     ^^^^^^ module t::second
        tt::second::Key p = 0;
    //      ^^^^^^ module tt::second
    tt::first: module tt::first
    s::copy: module s::copy
    keys::size: int size()
    wrap::size: int size()
    |}]

let%expect_test "what a module that is declared further down has" =
  check [ Hover; Definition ]
    {|module type Any { type Key; }

module cell(elem : Any) {
    type Cell = struct { elem::Key key; };
//       ^^^^ def:Cell
}

module ints {
    type Key = int;
}

module top(elem : Any) {
    module inner {
        module own = cell(ints);
//             ^^^ def:own

        type Both = struct { own::Cell first; late::Cell second; };
//                           ^^^ own
//                                ^^^^ Cell
//                                            ^^^^ late
//                                                  ^^^^ Cell

        late::Cell* none(late::Cell* cell) {
//            ^^^^ Cell
            late::Cell copy = *cell;
//                ^^^^ Cell
            return cell;
        }
    }

    module late = cell(elem);
//         ^^^^ def:late
}

module x = top(ints);
|};
  [%expect
    {|
    own: module inner::own
    Cell, which differs:
            type Both = struct { own::Cell first; late::Cell second; };
    //                                ^^^^ type Cell = struct { int key; };
    //                                                  ^^^^ type Cell = struct { Key key; };
            late::Cell* none(late::Cell* cell) {
    //            ^^^^ type Cell = struct { Key key; };
                late::Cell copy = *cell;
    //                ^^^^ type Cell = struct { Key key; };
    late: module late
    |}]

let%expect_test "in a module that is written in the file" =
  check [ Hover; Definition ]
    {|//- /main.clm
module type Any { type Key; }
//                     ^^^ def:arg::Key

module elem = #include "a";

module outer {
//     ^^^^^ outer def
    module elem {
//  ^^^^^^ module
//         ^^^^ outer::elem def def:module
        type Key = int;
//           ^^^ def:outer::elem::Key

        int three = 3;
    }

    type Pair = struct { elem::Key a; };
//       ^^^^ Pair def
//                       ^^^^ outer::elem
//                             ^^^ outer::elem::Key

    int count = 0;
//      ^^^^^ count def

    module deep {
//         ^^^^ deep def
        int first(Pair pair) {
//          ^^^^^ first def
//                ^^^^ Pair
            count++;
//          ^^^^^ count
            return pair.a;
        }
//      | brace
    }

    module cell(arg : Any) {
//         ^^^^ def:cell
        int go(arg::Key* key, Pair* pair) { return count; }
//          ^^ def:go
//                  ^^^ arg::Key
//                            ^^^^ Pair
//                                                 ^^^^^ count
    }
}

int f(outer::Pair pair, elem::Key* key) {
//    ^^^^^ outer
//           ^^^^ Pair
//                      ^^^^ elem
//                            ^^^ elem::Key
    outer::count = 1;
//         ^^^^^ count
    return outer::deep::first(pair) + outer::elem::three;
//                ^^^^ deep
//                      ^^^^^ first
//                                           ^^^^ outer::elem
}

module made = outer::cell(elem);
//                   ^^^^ cell
int g(char* key, outer::Pair* pair) { return made::go(key, pair); }
//                                                 ^^ go
//- /a.clm
type Key = char;
| // def:elem
//   ^^^ def:elem::Key
|};
  [%expect
    {|
    outer: module outer
    module: module outer::elem
    outer::elem: module outer::elem
    Pair: type Pair = struct {
        int a;
    };
    outer::elem::Key: type Key = int;
    count: int count
    deep: module outer::deep
    first: int first(Pair)
    brace: nothing
    arg::Key: type Key;
    elem: module a
    elem::Key: type Key = char;
    cell: module cell(arg : Any)
    go: int go(char*, Pair*)
    |}]

let%expect_test "in a module with a body and a module type" =
  check
    [ Hover; Declaration; Definition ]
    {|module type Stack {
    type Item;
//       ^^^^ decl:stack::Item decl:elem::Item def:elem::Item
    Item* top();
//        ^^^ Stack::top decl def decl:stack::top decl:a::shown::top
}

module stack : Stack {
//     ^^^^^ stack decl def
    type Item = struct { int value; };
//       ^^^^ decl:Item def:Item def:stack::Item

    Item kept = { 0 };
//  ^^^^ Item
//       ^^^^ decl:kept def:kept

    Item* top() { return &kept; }
//        ^^^ decl:top def:top def:stack::top
//                        ^^^^ kept

    Item* same() { return top(); }
//                        ^^^ top
}

int f(stack::Item* item) { return item == stack::top() ? 1 : 0; }
//           ^^^^ stack::Item
//                                        ^^^^^ stack
//                                               ^^^ stack::top

module holds(elem : Stack) {
    module inner {
//         ^^^^^ decl:inner def:inner
        int go(elem::Item* item) { return 1; }
//          ^^ decl:go def:go
    }

    module shown : Stack {
//         ^^^^^ decl:shown def:shown
        type Item = elem::Item*?;
//                        ^^^^ elem::Item

        Item kept = nullptr;

        Item* top() { return &kept; }
//            ^^^ def:a::shown::top
    }
}

module ints {
    type Item = int;

    Item kept = 1;

    Item* top() { return &kept; }
}

module a = holds(ints);
int g() { return a::inner::go(ints::top()) + (a::shown::top() ? 1 : 0); }
//                  ^^^^^ inner
//                         ^^ go
//                                               ^^^^^ shown
//                                                      ^^^ a::shown::top
|};
  [%expect
    {|
    Stack::top: Item* top()
    stack: module stack
    Item: type Item = struct {
        int value;
    };
    kept: Item kept
    top: Item* top()
    stack::Item: type Item;
    stack::top: Item* top()
    elem::Item: type Item;
    inner: module a::inner
    go: int go(int*)
    shown: module a::shown
    a::shown::top: Item* top()
    |}]

let%expect_test "in a module that the interface declares" =
  check
    [ Hover; Declaration; Definition ]
    {|//- /main.clm
module lib = #include "lib";
int f(lib::counter::Step step) { return lib::counter::add(step); }
//         ^^^^^^^ lib::counter
//                  ^^^^ Step
//                                                    ^^^ lib::counter::add
//- /lib.clmi
module counter : {
//     ^^^^^^^ decl:lib::counter
    type Step = struct { int by; };
//       ^^^^ decl:Step def:Step
    int add(Step step);
//      ^^^ decl:lib::counter::add
};
//- /lib.clm
module counter {
//     ^^^^^^^ counter decl def def:lib::counter
    int count = 0;

    int add(Step step) {
//      ^^^ decl:counter::add def:lib::counter::add def:counter::add
//          ^^^^ Step
        count += step.by;
        return count;
    }
}

int seen() { return counter::count + counter::add({ 1 }); }
//                                   ^^^^^^^ counter
//                                            ^^^ counter::add
|};
  [%expect
    {|
    lib::counter: module counter
    Step: type Step = struct {
        int by;
    };
    lib::counter::add: int add(Step)
    counter: module counter
    counter::add: int add(Step)
    |}]

let%expect_test "a module that an interface declares, defined elsewhere" =
  check [ Definition ]
    {|//- /main.clm
module a = #include "a";
int main() { return a::m::f(); }
//                     ^ m
//                        ^ f
//- /a.clmi
module type S { int f(); }

module m : S;
//- /b.clmi
module type S { int f(); }

module m : S;
//- /a.clm
module b = #include "b";
module m = b::m;
//- /b.clm
module a = #include "a";

module m {
//     ^ def:m
    int n = 0;

    int f() { return n; }
//      ^ def:f
}
|};
  [%expect {| |}];
  check [ Definition ]
    {|//- /main.clm
module a = #include "a";
int main() { return a::m::f(); }
//                     ^ m
//                        ^ f
//- /a.clmi
module type S { int f(); }

module m : S;
//     ^ def:m
//- /b.clmi
module type S { int f(); }
//                  ^ def:f

module m : S;
//- /a.clm
module b = #include "b";
module m = b::m;
//- /b.clm
module a = #include "a";
module m = a::m;
|};
  [%expect {| |}]

let%expect_test "another name for a module that the interface declares" =
  (* `inner` is `t` by another name, so it is defined where `t` is *)
  check [ Definition ]
    {|//- /one.clm
type T = int;
| // def:t
//- /lib.clmi
module type Shape { type T; }
module t : Shape;
//     ^ t
module type Holds { module inner = t; }
//                         ^^^^^ t
//- /lib.clm
module one = #include "one";
module t = one;
|};
  [%expect {| |}]

let%expect_test
    "another name that defines what the module type of a body declares" =
  (* `t` in the body of `f` declares the `t` that `R` declares, which the body
     defines as `one`. So it is defined where `one` is *)
  check
    [ Declaration; Definition ]
    {|//- /one.clm
type T = int;
| // def:t
//- /main.clm
module one = #include "one";

module type Shape { type T; }

module type R { module t : Shape; }
//                     ^ decl:t

module f(e : Shape) : R {
    module t = one;
//         ^ t
}
|};
  [%expect {| |}]

let%expect_test "through several modules to the code" =
  check
    [ Declaration; Definition ]
    {|//- /main.clm
module lib = #include "lib";

module type Counter {
    type Step;
    int next();
//      ^^^^ decl:next
}

module one : Counter {
    type Step = int;

    int next() { return 1; }
//      ^^^^ def:next
}

module two : Counter = one;

module three : Counter = two;

module outer {
    module inner : Counter = three;
}

module mine = lib::maker(lib::far);

int main() {
    int step = 1;
    return one::next()
//              ^^^^ next
        + two::next()
//             ^^^^ next
        + three::next()
//               ^^^^ next
        + outer::inner::next()
//                      ^^^^ next
        + lib::counter::add(1)
//                      ^^^ counter::add
        + lib::far::add(1)
//                  ^^^ far::add
        + lib::made::add(1)
//                   ^^^ maker::add
        + mine::add(step);
//              ^^^ maker::add
}
//- /lib.clmi
module type Adder { int add(int n); }
//                      ^^^ decl:counter::add decl:far::add decl:maker::add

module counter : Adder;

module far : Adder;

module made : Adder;

module maker(elem : Adder) : Adder;
//- /lib.clm
module impl = #include "impl";

module counter {
    int count = 0;

    int add(int n) {
//      ^^^ def:counter::add
        count += n;
        return count;
    }
}

module far = impl;

module maker(e : Adder) : Adder {
    int add(int n) { return e::add(n) + 1; }
//      ^^^ def:maker::add
}

module made = maker(counter);
//- /impl.clm
int count = 0;

int add(int n) {
//  ^^^ def:far::add
    count += n;
    return count;
}
|};
  [%expect {| |}];
  check
    [ Declaration; Definition ]
    {|//- /circle.clm
module a = #include "a";

int main() { return a::m::get(); }
//                     ^ m
//                        ^^^ get
//- /a.clmi
module m : { int get(); };
//     ^ decl:m def:m
//               ^^^ decl:get
//- /a.clm
module b = #include "b";

module m = b::m;
//- /b.clmi
module m : { int get(); };
//               ^^^ def:get
//- /b.clm
module a = #include "a";

module m = a::m;
|};
  [%expect {| |}]

let%expect_test "two module types at one offset, each in a file of its own" =
  check [ Hover; Definition ]
    {|//- /a.clm
module type K {
//          ^ def:K
    int g();
}
//- /main.clm
module type L {
//          ^ def:L
    int f();
}

module a = #include "a";

module one : a::K {
//              ^ K
    int g() { return 1; }
}

module two : L {
//           ^ L
    int f() { return 2; }
}
|};
  [%expect {|
    K: module type K
    L: module type L
    |}]

let%expect_test "references from other files to a module of a module type" =
  check [ References ]
    {|//- /lib.clmi
module type Any { type Key; }

module type Holds {
    module inner : Any;
//         ^^^^^ inner def
}

module s : Holds;
//- /one.clm
module lib = #include "lib";

lib::s::inner::Key* one(lib::s::inner::Key* key) { return key; }
//      ^^^^^ inner.2
//                              ^^^^^ inner.2
//- /two.clm
module lib = #include "lib";

lib::s::inner::Key* two(lib::s::inner::Key* key) { return key; }
//      ^^^^^ inner.2
//                              ^^^^^ inner.2
|};
  [%expect {| |}]
