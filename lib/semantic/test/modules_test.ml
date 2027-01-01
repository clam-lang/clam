open Fixture_queries

let%expect_test "a module with a module type, and what is in it" =
  check
    [ Hover; Declaration; Definition ]
    {|//- /main.clm
module type Ord {
    type Key;
//       ^^^ Key decl def decl:Key.2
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
//       ^^^ Key.2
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
//   ^^^ def:Key.2
int compare(int a, int b) { return a - b; }
//  ^^^^^^^ def:compare
|};
  [%expect
    {|
    Key: type Key;
    s: module s
    Key.2: type Key;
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
//       ^ def:T.2

    int next(T* t) { return *t; }
}

module two : Again = one;
//           ^^^^^ Again
module three : Counter<T = one::T> = one;
//             ^^^^^^^ Counter
//                     ^ T
//                         ^^^ one
//                              ^ T.2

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
    T.2: type T;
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
    inner (main.clm:4): module inner
    inner (main.clm:6): module inner
    inner (main.clm:10): module elem::inner
    both: module both
    deep: module deep
    |}]

let%expect_test "a second name of a module in what functors make" =
  check
    [ Hover; Definition; Declaration ]
    {|module type Any {
    type Key;
    int size();
//      ^^^^ decl:size
}

module type Has {
    module inner : Any;
//  ^^^^^^ module
//         ^^^^^ decl:inner decl:inner.2 decl:module def:inner def:module
    type Tag;
}

module keys {
//     ^^^^ def:copy.3 def:copy.5 def:first
    type Key = int;
//       ^^^ decl:Key.2 def:Key.2
    int size() {
//      ^^^^ def:size
        return 4;
    }
}

module has {
//     ^^^ def:whole.2
    module inner {
//         ^^^^^ def:copy.2 def:inner.2 def:second
        type Key = long;
//           ^^^ decl:Key def:Key
        int size() {
            return 8;
        }
    }
    type Tag = char;
//       ^^^ decl:Tag def:Tag
}

module sealed(elem : Any) {
//            ^^^^ def:copy
    module copy : Any = elem;
//         ^^^^ copy decl decl:copy.5
}

module of_inner(elem : Has) {
//              ^^^^ def:whole
    module copy = elem::inner;
//         ^^^^ decl:copy.2
//                      ^^^^^ inner
    module whole = elem;
//         ^^^^^ whole decl decl:whole.2
}

module wrap(elem : Any) {
    module in {
//         ^^ decl:in def:in
        module copy = elem;
//             ^^^^ decl:copy.3 decl:copy.4
    }
    type Key = elem::Key;
//       ^^^ decl:Key.3 def:Key.3
    int size() {
//      ^^^^ decl:size.2 def:size.2
        return elem::size() + 1;
    }
}

module two(left : Any, right : Any) {
//                     ^^^^^ decl:right def:right
    module first = left;
//         ^^^^^ decl:first decl:first.2
    module second = right;
//         ^^^^^^ decl:second
//                  ^^^^^ right
}

module s = sealed(keys);
module i = of_inner(has);
module w = wrap(keys);
//     ^ def:copy.4 def:first.2
module ww = wrap(w);
module t = two(keys, has::inner);
module tt = two(w, i::copy);

int main() {
    i::copy::Key a = 0;
//     ^^^^ copy.2
//           ^^^ Key
    i::whole::inner::Key b = 0;
//     ^^^^^ whole.2
//            ^^^^^ inner.2
//                   ^^^ Key
    i::whole::Tag c = 0;
//     ^^^^^ whole.2
//            ^^^ Tag
    w::in::copy::Key d = 0;
//     ^^ in
//         ^^^^ copy.3
//               ^^^ Key.2
    ww::in::copy::Key e = 0;
//          ^^^^ copy.4
//                ^^^ Key.3
    ww::Key f = 0;
//      ^^^ Key.3
    t::first::Key m = 0;
//     ^^^^^ first
//            ^^^ Key.2
    t::second::Key n = 0;
//     ^^^^^^ second
//             ^^^ Key
    tt::first::Key o = 0;
//      ^^^^^ first.2
//             ^^^ Key.3
    tt::second::Key p = 0;
//      ^^^^^^ second
//              ^^^ Key
    return (int)(a + b + c + d + e + f + m + n + o + p) + s::copy::size() + tt::first::size() + tt::second::size();
//                                                           ^^^^ copy.5
//                                                                 ^^^^ size
//                                                                                     ^^^^ size.2
}
|};
  [%expect
    {|
    module: module inner
    copy: module copy
    inner: module elem::inner
    whole: module whole
    right: module right
    copy.2: module i::copy
    Key: type Key = long;
    whole.2: module i::whole
    inner.2: module i::whole::inner
    Tag: type Tag = char;
    in: module w::in
    copy.3: module w::in::copy
    Key.2: type Key = int;
    copy.4: module ww::in::copy
    Key.3: type Key = int;
    first: module t::first
    second (main.clm:67): module t::second
    second (main.clm:69): module tt::second
    first.2: module tt::first
    copy.5: module s::copy
    size: int size()
    size.2: int size()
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
    Cell (main.clm:15): type Cell = struct {
        int key;
    };
    Cell (main.clm:15): type Cell = struct {
        Key key;
    };
    Cell (main.clm:17): type Cell = struct {
        Key key;
    };
    Cell (main.clm:18): type Cell = struct {
        Key key;
    };
    late: module late
    |}]

let%expect_test "in a module that is written in the file" =
  check [ Hover; Definition ]
    {|//- /main.clm
module type Any {
    type Key;
//       ^^^ def:Key.2
}

module elem = #include "a";

module outer {
//     ^^^^^ outer def
    module elem {
//  ^^^^^^ module
//         ^^^^ elem def def:module
        type Key = int;
//           ^^^ def:Key
    }

    type Pair = struct { elem::Key a; };
//       ^^^^ Pair def
//                       ^^^^ elem
//                             ^^^ Key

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
//                  ^^^ Key.2
//                            ^^^^ Pair
//                                                 ^^^^^ count
    }
}

int f(outer::Pair pair, elem::Key* key) {
//    ^^^^^ outer
//           ^^^^ Pair
//                      ^^^^ elem.2
//                            ^^^ Key.3
    outer::count = 1;
//         ^^^^^ count
    return outer::deep::first(pair) + outer::elem::three;
//                ^^^^ deep
//                      ^^^^^ first
//                                           ^^^^ elem
//                                                 ^^^^^ error: cannot find `three` in module `elem`
}

module made = outer::cell(elem);
//                   ^^^^ cell
int g() { return made::go(nullptr, nullptr); }
//                     ^^ go
//                        ^^^^^^^ error: mismatched types
//                                 ^^^^^^^ error: mismatched types
//- /a.clm
type Key = char;
| // def:elem.2
//   ^^^ def:Key.3
|};
  [%expect
    {|
    outer: module outer
    module: module outer::elem
    elem: module outer::elem
    Pair: type Pair = struct {
        int a;
    };
    Key: type Key = int;
    count: int count
    deep: module outer::deep
    first: int first(Pair)
    brace: nothing
    Key.2: type Key;
    elem.2: module a
    Key.3: type Key = char;
    cell: module cell(arg : Any)
    go: int go(char*, Pair*)
    |}]

let%expect_test "in a module with a body and a module type" =
  check
    [ Hover; Declaration; Definition ]
    {|module type Stack {
    type Item;
//       ^^^^ decl:Item.2 decl:Item.3 def:Item.3
    Item* top();
//        ^^^ top decl def decl:top.3 decl:top.4
}

module stack : Stack {
//     ^^^^^ stack decl def
    type Item = struct { int value; };
//       ^^^^ decl:Item def:Item def:Item.2

    Item kept = { 0 };
//  ^^^^ Item
//       ^^^^ decl:kept def:kept

    Item* top() { return &kept; }
//        ^^^ decl:top.2 def:top.2 def:top.3
//                        ^^^^ kept

    Item* same() { return top(); }
//                        ^^^ top.2
}

int f(stack::Item* item) { return item == stack::top() ? 1 : 0; }
//           ^^^^ Item.2
//                                        ^^^^^ stack
//                                               ^^^ top.3

module holds(elem : Stack) {
    module inner {
//         ^^^^^ decl:inner def:inner
        int go(elem::Item* item) { return 1; }
//          ^^ decl:go def:go
    }

    module shown : Stack {
//         ^^^^^ decl:shown def:shown
        type Item = elem::Item*;
//                        ^^^^ Item.3

        Item kept = elem::top();
//                  ^^^^^^^^^^^ error: attempt to use a non-constant value in the initializer of a module-level variable

        Item* top() { return &kept; }
//            ^^^ def:top.4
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
//                                                      ^^^ top.4
|};
  [%expect
    {|
    top: Item* top()
    stack: module stack
    Item: type Item = struct {
        int value;
    };
    kept: Item kept
    top.2: Item* top()
    Item.2: type Item;
    top.3: Item* top()
    Item.3: type Item;
    inner: module a::inner
    go: int go(int*)
    shown: module a::shown
    top.4: Item* top()
    |}]

let%expect_test "in a module that the interface declares" =
  check
    [ Hover; Declaration; Definition ]
    {|//- /main.clm
module lib = #include "lib";
int f(lib::counter::Step step) { return lib::counter::add(step); }
//         ^^^^^^^ counter
//                  ^^^^ Step
//                                                    ^^^ add
//- /lib.clmi
module counter : {
//     ^^^^^^^ decl:counter
    type Step = struct { int by; };
//       ^^^^ decl:Step def:Step
    int add(Step step);
//      ^^^ decl:add
};
//- /lib.clm
module counter {
//     ^^^^^^^ counter.2 decl def def:counter
    int count = 0;

    int add(Step step) {
//      ^^^ decl:add.2 def:add def:add.2
//          ^^^^ Step
        count += step.by;
        return count;
    }
}

int seen() { return counter::count + counter::add({ 1 }); }
//                                   ^^^^^^^ counter.2
//                                            ^^^ add.2
|};
  [%expect
    {|
    counter: module counter
    Step: type Step = struct {
        int by;
    };
    add: int add(Step)
    counter.2: module counter
    add.2: int add(Step)
    |}]

let%expect_test "a module that an interface declares, defined elsewhere" =
  check [ Definition ]
    {|//- /main.clm
module a = #include "a";
int main() { return a::m::f(); }
//                     ^ m
//                        ^ f
//- /a.clmi
module type S {
    int f();
}

module m : S;
//- /b.clmi
module type S {
    int f();
}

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
module type S {
    int f();
}

module m : S;
//     ^ def:m
//- /b.clmi
module type S {
    int f();
//      ^ def:f
}

module m : S;
//- /a.clm
module b = #include "b";
module m = b::m;
//- /b.clm
module a = #include "a";
module m = a::m;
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
    one::Step step = 0;
//  ^^^^^^^^^ error: the size of `Step` is not known
    return one::next()
//              ^^^^ next
        + two::next()
//             ^^^^ next
        + three::next()
//               ^^^^ next
        + outer::inner::next()
//                      ^^^^ next
        + lib::counter::add(1)
//                      ^^^ add
        + lib::far::add(1)
//                  ^^^ add.2
        + lib::made::add(1)
//                   ^^^ add.3
        + mine::add(step);
//              ^^^ add.3
}
//- /lib.clmi
module type Adder { int add(int n); }
//                      ^^^ decl:add decl:add.2 decl:add.3

module counter : Adder;

module far : Adder;

module made : Adder;

module maker(elem : Adder) : Adder;
//- /lib.clm
module impl = #include "impl";

module counter {
    int count = 0;

    int add(int n) {
//      ^^^ def:add
        count += n;
        return count;
    }
}

module far = impl;

module maker(e : Adder) : Adder {
    int add(int n) { return e::add(n) + 1; }
//      ^^^ def:add.3
}

module made = maker(counter);
//- /impl.clm
int count = 0;

int add(int n) {
//  ^^^ def:add.2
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
