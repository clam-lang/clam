open Places

let%expect_test "a module with a module type, and what is in it" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module int_ord = #include "int_ord";
module s : Ord = int_ord;
module ints : Ord<Key = int> = int_ord;

int f(s::Key* k) { return ints::compare(1, 2); }

module cell(elem : Ord) {
    int g(elem::Key* k) { return 0; }
}
|}
      );
      ( "int_ord.clm",
        {|type Key = int;
int compare(int a, int b) { return a - b; }
|} );
    ]
  in
  let places =
    [
      place "main.clm" "s::Key";
      place "main.clm" "Key* k) { return ints";
      place "main.clm" "ints::compare";
      place "main.clm" "compare(1";
      place "main.clm" "elem::Key";
      place "main.clm" "Key* k) { return 0";
      place "main.clm" "Key;";
    ]
  in
  hover files places;
  declaration files places;
  definition files places;
  [%expect
    {|
    s::Key -> module s
    Key* k) { return ints -> type Key;
    ints::compare -> module ints
    compare(1 -> int compare(int, int)
    elem::Key -> module elem
    Key* k) { return 0 -> type Key;
    Key; -> type Key;
    s::Key -> main.clm:7:8-7:9
    Key* k) { return ints -> main.clm:2:10-2:13
    ints::compare -> main.clm:8:8-8:12
    compare(1 -> main.clm:3:9-3:16
    elem::Key -> main.clm:12:13-12:17
    Key* k) { return 0 -> main.clm:2:10-2:13
    Key; -> main.clm:2:10-2:13
    s::Key -> int_ord.clm:1:1-1:1
    Key* k) { return ints -> int_ord.clm:1:6-1:9
    ints::compare -> int_ord.clm:1:1-1:1
    compare(1 -> int_ord.clm:2:5-2:12
    elem::Key -> main.clm:12:13-12:17
    Key* k) { return 0 -> main.clm:2:10-2:13
    Key; -> main.clm:2:10-2:13
    |}]

let%expect_test "a module type, where a module is given one" =
  let files =
    [
      ( "ord.clm",
        {|module type Ord {
    type Key;
    int compare(Key* a, Key* b);
    module type Step { int by; }
}
|}
      );
      ( "main.clm",
        {|module ord = #include "ord";

module type Counter {
    type T;
    int next(T* t);
}

module type Again = Counter;
module type Ints = ord::Ord<Key = int>;

module one : Counter {
    type T = int;

    int next(T* t) { return *t; }
}

module two : Again = one;
module three : Counter<T = one::T> = one;

module box(elem : ord::Ord, ints : Ints) {
    module type Held {
        type Item;
        Item* item(elem::Key* key);
    }

    module inner : Held<Item = elem::Key> {
        type Item = elem::Key;

        Item* item(elem::Key* key) { return key; }
    }

    module step : elem::Step {
        int by = 1;
    }
}

module type Outer {
    module type In { type Id; }
    module deep : In;
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "Counter {";
      place "main.clm" "T* t";
      place "main.clm" "Again";
      place "main.clm" "Counter;";
      place "main.clm" "Ints";
      place "main.clm" "ord::Ord<";
      place "main.clm" "Ord<";
      place "main.clm" "Key = int";
      place "main.clm" "int>";
      place "main.clm" "Counter {" ~nth:1;
      place "main.clm" "Again" ~nth:1;
      place "main.clm" "Counter<";
      place "main.clm" "T = one";
      place "main.clm" "one::T>";
      place "main.clm" "T>";
      place "main.clm" "Ord,";
      place "main.clm" "Ints)";
      place "main.clm" "Held {";
      place "main.clm" "Item;";
      place "main.clm" "Held<";
      place "main.clm" "Item = elem::Key>";
      place "main.clm" "elem::Key>";
      place "main.clm" "Key>";
      place "main.clm" "Step";
      place "main.clm" "In;";
    ]
  in
  hover files places;
  [%expect
    {|
    Counter { -> module type Counter
    T* t -> type T;
    Again -> module type Counter
    Counter; -> module type Counter
    Ints -> module type Ints
    ord::Ord< -> module ord
    Ord< -> module type Ord
    Key = int -> type Key;
    int> -> nothing
    Counter { -> module type Counter
    Again -> module type Counter
    Counter< -> module type Counter
    T = one -> type T;
    one::T> -> module one
    T> -> type T;
    Ord, -> module type Ord
    Ints) -> module type Ints
    Held { -> module type Held
    Item; -> type Item;
    Held< -> module type Held
    Item = elem::Key> -> type Item;
    elem::Key> -> module elem
    Key> -> type Key;
    Step -> module type Step
    In; -> module type In
    |}];
  definition files places;
  [%expect
    {|
    Counter { -> main.clm:3:13-3:20
    T* t -> main.clm:4:10-4:11
    Again -> main.clm:3:13-3:20
    Counter; -> main.clm:3:13-3:20
    Ints -> main.clm:9:13-9:17
    ord::Ord< -> ord.clm:1:1-1:1
    Ord< -> ord.clm:1:13-1:16
    Key = int -> ord.clm:2:10-2:13
    int> -> nothing
    Counter { -> main.clm:3:13-3:20
    Again -> main.clm:3:13-3:20
    Counter< -> main.clm:3:13-3:20
    T = one -> main.clm:4:10-4:11
    one::T> -> main.clm:11:8-11:11
    T> -> main.clm:12:10-12:11
    Ord, -> ord.clm:1:13-1:16
    Ints) -> main.clm:9:13-9:17
    Held { -> main.clm:21:17-21:21
    Item; -> main.clm:22:14-22:18
    Held< -> main.clm:21:17-21:21
    Item = elem::Key> -> main.clm:22:14-22:18
    elem::Key> -> main.clm:20:12-20:16
    Key> -> ord.clm:2:10-2:13
    Step -> ord.clm:4:17-4:21
    In; -> main.clm:38:17-38:19
    |}]

let%expect_test "a module that a module type declares" =
  let files =
    [
      ( "main.clm",
        {|module type Any { type Key; }

module type Has {
    module inner : Any;
    module both : { module deep : Any; };
    inner::Key first();
}

module cell(elem : Has) {
    module copy = elem::inner;
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "module inner";
      place "main.clm" "inner : Any";
      place "main.clm" "both";
      place "main.clm" "deep";
      place "main.clm" "inner::Key";
      place "main.clm" "inner;";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    module inner -> module inner
    inner : Any -> module inner
    both -> module both
    deep -> module deep
    inner::Key -> module inner
    inner; -> module elem::inner
    module inner -> main.clm:4:12-4:17
    inner : Any -> main.clm:4:12-4:17
    both -> main.clm:5:12-5:16
    deep -> main.clm:5:28-5:32
    inner::Key -> main.clm:4:12-4:17
    inner; -> main.clm:4:12-4:17
    |}]

let%expect_test "a second name of a module in what functors make" =
  let files =
    [
      ( "main.clm",
        {|module type Any {
    type Key;
    int size();
}

module type Has {
    module inner : Any;
    type Tag;
}

module keys {
    type Key = int;
    int size() {
        return 4;
    }
}

module has {
    module inner {
        type Key = long;
        int size() {
            return 8;
        }
    }
    type Tag = char;
}

module sealed(elem : Any) {
    module copy : Any = elem;
}

module of_inner(elem : Has) {
    module copy = elem::inner;
    module whole = elem;
}

module wrap(elem : Any) {
    module in {
        module copy = elem;
    }
    type Key = elem::Key;
    int size() {
        return elem::size() + 1;
    }
}

module two(left : Any, right : Any) {
    module first = left;
    module second = right;
}

module s = sealed(keys);
module i = of_inner(has);
module w = wrap(keys);
module ww = wrap(w);
module t = two(keys, has::inner);
module tt = two(w, i::copy);

int main() {
    i::copy::Key a = 0;
    i::whole::inner::Key b = 0;
    i::whole::Tag c = 0;
    w::in::copy::Key d = 0;
    ww::in::copy::Key e = 0;
    ww::Key f = 0;
    t::first::Key m = 0;
    t::second::Key n = 0;
    tt::first::Key o = 0;
    tt::second::Key p = 0;
    return (int)(a + b + c + d + e + f + m + n + o + p) + s::copy::size() + tt::first::size() + tt::second::size();
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "module inner : Any";
      place "main.clm" "copy : Any";
      place "main.clm" "inner;";
      place "main.clm" "whole = ";
      place "main.clm" "right;";
      place "main.clm" "copy::Key a";
      place "main.clm" "Key a";
      place "main.clm" "whole::inner";
      place "main.clm" "inner::Key b";
      place "main.clm" "Key b";
      place "main.clm" "whole::Tag";
      place "main.clm" "Tag c";
      place "main.clm" "in::copy::Key d";
      place "main.clm" "copy::Key d";
      place "main.clm" "Key d";
      place "main.clm" "copy::Key e";
      place "main.clm" "Key e";
      place "main.clm" "Key f";
      place "main.clm" "first::Key m";
      place "main.clm" "Key m";
      place "main.clm" "second::Key n";
      place "main.clm" "Key n";
      place "main.clm" "first::Key o";
      place "main.clm" "Key o";
      place "main.clm" "second::Key p";
      place "main.clm" "Key p";
      place "main.clm" "copy::size";
      place "main.clm" "size() + tt::first";
      place "main.clm" "size() + tt::second";
    ]
  in
  hover files places;
  definition files places;
  declaration files places;
  [%expect
    {|
    module inner : Any -> module inner
    copy : Any -> module copy
    inner; -> module elem::inner
    whole =  -> module whole
    right; -> module right
    copy::Key a -> module i::copy
    Key a -> type Key = long;
    whole::inner -> module i::whole
    inner::Key b -> module i::whole::inner
    Key b -> type Key = long;
    whole::Tag -> module i::whole
    Tag c -> type Tag = char;
    in::copy::Key d -> module w::in
    copy::Key d -> module w::in::copy
    Key d -> type Key = int;
    copy::Key e -> module ww::in::copy
    Key e -> type Key = int;
    Key f -> type Key = int;
    first::Key m -> module t::first
    Key m -> type Key = int;
    second::Key n -> module t::second
    Key n -> type Key = long;
    first::Key o -> module tt::first
    Key o -> type Key = int;
    second::Key p -> module tt::second
    Key p -> type Key = long;
    copy::size -> module s::copy
    size() + tt::first -> int size()
    size() + tt::second -> int size()
    module inner : Any -> main.clm:7:12-7:17
    copy : Any -> main.clm:28:15-28:19
    inner; -> main.clm:7:12-7:17
    whole =  -> main.clm:32:17-32:21
    right; -> main.clm:47:24-47:29
    copy::Key a -> main.clm:19:12-19:17
    Key a -> main.clm:20:14-20:17
    whole::inner -> main.clm:18:8-18:11
    inner::Key b -> main.clm:19:12-19:17
    Key b -> main.clm:20:14-20:17
    whole::Tag -> main.clm:18:8-18:11
    Tag c -> main.clm:25:10-25:13
    in::copy::Key d -> main.clm:38:12-38:14
    copy::Key d -> main.clm:11:8-11:12
    Key d -> main.clm:12:10-12:13
    copy::Key e -> main.clm:54:8-54:9
    Key e -> main.clm:41:10-41:13
    Key f -> main.clm:41:10-41:13
    first::Key m -> main.clm:11:8-11:12
    Key m -> main.clm:12:10-12:13
    second::Key n -> main.clm:19:12-19:17
    Key n -> main.clm:20:14-20:17
    first::Key o -> main.clm:54:8-54:9
    Key o -> main.clm:41:10-41:13
    second::Key p -> main.clm:19:12-19:17
    Key p -> main.clm:20:14-20:17
    copy::size -> main.clm:11:8-11:12
    size() + tt::first -> main.clm:13:9-13:13
    size() + tt::second -> main.clm:42:9-42:13
    module inner : Any -> main.clm:7:12-7:17
    copy : Any -> main.clm:29:12-29:16
    inner; -> main.clm:7:12-7:17
    whole =  -> main.clm:34:12-34:17
    right; -> main.clm:47:24-47:29
    copy::Key a -> main.clm:33:12-33:16
    Key a -> main.clm:20:14-20:17
    whole::inner -> main.clm:34:12-34:17
    inner::Key b -> main.clm:7:12-7:17
    Key b -> main.clm:20:14-20:17
    whole::Tag -> main.clm:34:12-34:17
    Tag c -> main.clm:25:10-25:13
    in::copy::Key d -> main.clm:38:12-38:14
    copy::Key d -> main.clm:39:16-39:20
    Key d -> main.clm:12:10-12:13
    copy::Key e -> main.clm:39:16-39:20
    Key e -> main.clm:41:10-41:13
    Key f -> main.clm:41:10-41:13
    first::Key m -> main.clm:48:12-48:17
    Key m -> main.clm:12:10-12:13
    second::Key n -> main.clm:49:12-49:18
    Key n -> main.clm:20:14-20:17
    first::Key o -> main.clm:48:12-48:17
    Key o -> main.clm:41:10-41:13
    second::Key p -> main.clm:49:12-49:18
    Key p -> main.clm:20:14-20:17
    copy::size -> main.clm:29:12-29:16
    size() + tt::first -> main.clm:3:9-3:13
    size() + tt::second -> main.clm:42:9-42:13
    |}]

let%expect_test "what a module that is declared further down has" =
  let files =
    [
      ( "main.clm",
        {|module type Any { type Key; }

module cell(elem : Any) {
    type Cell = struct { elem::Key key; };
}

module ints {
    type Key = int;
}

module top(elem : Any) {
    module inner {
        module own = cell(ints);

        type Both = struct { own::Cell first; late::Cell second; };

        late::Cell* none(late::Cell* cell) {
            late::Cell copy = *cell;
            return cell;
        }
    }

    module late = cell(elem);
}

module x = top(ints);
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "own::Cell";
      place "main.clm" "Cell first";
      place "main.clm" "late::Cell second";
      place "main.clm" "Cell second";
      place "main.clm" "Cell* none";
      place "main.clm" "Cell copy";
    ]
  in
  hover files places;
  [%expect
    {|
    own::Cell -> module inner::own
    Cell first -> type Cell = struct {
        int key;
    };
    late::Cell second -> module late
    Cell second -> type Cell = struct {
        Key key;
    };
    Cell* none -> type Cell = struct {
        Key key;
    };
    Cell copy -> type Cell = struct {
        Key key;
    };
    |}];
  definition files places;
  [%expect
    {|
    own::Cell -> main.clm:13:16-13:19
    Cell first -> main.clm:4:10-4:14
    late::Cell second -> main.clm:23:12-23:16
    Cell second -> main.clm:4:10-4:14
    Cell* none -> main.clm:4:10-4:14
    Cell copy -> main.clm:4:10-4:14
    |}]

let%expect_test "in a module that is written in the file" =
  let files =
    [
      ( "main.clm",
        {|module type Any {
    type Key;
}

module elem = #include "a";

module outer {
    module elem {
        type Key = int;
    }

    type Pair = struct { elem::Key a; };

    int count = 0;

    module deep {
        int first(Pair pair) {
            count++;
            return pair.a;
        }
    }

    module cell(arg : Any) {
        int go(arg::Key* key, Pair* pair) { return count; }
    }
}

int f(outer::Pair pair, elem::Key* key) {
    outer::count = 1;
    return outer::deep::first(pair) + outer::elem::three;
}

module made = outer::cell(elem);
int g() { return made::go(nullptr, nullptr); }
|}
      );
      ("a.clm", "type Key = char;\n");
    ]
  in
  let places =
    [
      place "main.clm" "outer {";
      place "main.clm" "module elem {";
      place "main.clm" "elem {";
      place "main.clm" "Pair = struct";
      place "main.clm" "elem::Key a";
      place "main.clm" "Key a;";
      place "main.clm" "Pair pair) {\n            count";
      place "main.clm" "count = 0";
      place "main.clm" "first(Pair";
      place "main.clm" "count++";
      place "main.clm" "deep {";
      place "main.clm" "}\n    }\n\n    module cell";
      place "main.clm" "Key* key, Pair*";
      place "main.clm" "Pair* pair)";
      place "main.clm" "count; }";
      place "main.clm" "outer::Pair";
      place "main.clm" "Pair pair, elem";
      place "main.clm" "elem::Key* key)";
      place "main.clm" "Key* key) {\n    outer";
      place "main.clm" "count = 1";
      place "main.clm" "deep::first";
      place "main.clm" "first(pair)";
      place "main.clm" "elem::three";
      place "main.clm" "cell(elem)";
      place "main.clm" "go(nullptr";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    outer { -> module outer
    module elem { -> module outer::elem
    elem { -> module outer::elem
    Pair = struct -> type Pair = struct {
        int a;
    };
    elem::Key a -> module outer::elem
    Key a; -> type Key = int;
    Pair pair) {
                count -> type Pair = struct {
        int a;
    };
    count = 0 -> int count
    first(Pair -> int first(Pair)
    count++ -> int count
    deep { -> module outer::deep
    }
        }

        module cell -> nothing
    Key* key, Pair* -> type Key;
    Pair* pair) -> type Pair = struct {
        int a;
    };
    count; } -> int count
    outer::Pair -> module outer
    Pair pair, elem -> type Pair = struct {
        int a;
    };
    elem::Key* key) -> module a
    Key* key) {
        outer -> type Key = char;
    count = 1 -> int count
    deep::first -> module outer::deep
    first(pair) -> int first(Pair)
    elem::three -> module outer::elem
    cell(elem) -> module cell(arg : Any)
    go(nullptr -> int go(char*, Pair*)
    outer { -> main.clm:7:8-7:13
    module elem { -> main.clm:8:12-8:16
    elem { -> main.clm:8:12-8:16
    Pair = struct -> main.clm:12:10-12:14
    elem::Key a -> main.clm:8:12-8:16
    Key a; -> main.clm:9:14-9:17
    Pair pair) {
                count -> main.clm:12:10-12:14
    count = 0 -> main.clm:14:9-14:14
    first(Pair -> main.clm:17:13-17:18
    count++ -> main.clm:14:9-14:14
    deep { -> main.clm:16:12-16:16
    }
        }

        module cell -> nothing
    Key* key, Pair* -> main.clm:2:10-2:13
    Pair* pair) -> main.clm:12:10-12:14
    count; } -> main.clm:14:9-14:14
    outer::Pair -> main.clm:7:8-7:13
    Pair pair, elem -> main.clm:12:10-12:14
    elem::Key* key) -> a.clm:1:1-1:1
    Key* key) {
        outer -> a.clm:1:6-1:9
    count = 1 -> main.clm:14:9-14:14
    deep::first -> main.clm:16:12-16:16
    first(pair) -> main.clm:17:13-17:18
    elem::three -> main.clm:8:12-8:16
    cell(elem) -> main.clm:23:12-23:16
    go(nullptr -> main.clm:24:13-24:15
    |}]

let%expect_test "in a module with a body and a module type" =
  let files =
    [
      ( "main.clm",
        {|module type Stack {
    type Item;
    Item* top();
}

module stack : Stack {
    type Item = struct { int value; };

    Item kept = { 0 };

    Item* top() { return &kept; }

    Item* same() { return top(); }
}

int f(stack::Item* item) { return item == stack::top() ? 1 : 0; }

module holds(elem : Stack) {
    module inner {
        int go(elem::Item* item) { return 1; }
    }

    module shown : Stack {
        type Item = elem::Item*;

        Item kept = elem::top();

        Item* top() { return &kept; }
    }
}

module ints {
    type Item = int;

    Item kept = 1;

    Item* top() { return &kept; }
}

module a = holds(ints);
int g() { return a::inner::go(ints::top()) + (a::shown::top() ? 1 : 0); }
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "stack : Stack";
      place "main.clm" "Item kept";
      place "main.clm" "kept; }";
      place "main.clm" "top(); }\n}\n\nint f";
      place "main.clm" "Item* item) { return item";
      place "main.clm" "stack::top() ?";
      place "main.clm" "top() ? 1 : 0; }\n\nmodule holds";
      place "main.clm" "Item*;";
      place "main.clm" "top();\n";
      place "main.clm" "inner::go";
      place "main.clm" "go(ints";
      place "main.clm" "shown::top";
      place "main.clm" "top() ? 1 : 0); }";
    ]
  in
  hover files places;
  declaration files places;
  definition files places;
  [%expect
    {|
    stack : Stack -> module stack
    Item kept -> type Item = struct {
        int value;
    };
    kept; } -> Item kept
    top(); }
    }

    int f -> Item* top()
    Item* item) { return item -> type Item;
    stack::top() ? -> module stack
    top() ? 1 : 0; }

    module holds -> Item* top()
    Item*; -> type Item;
    top();
     -> Item* top()
    inner::go -> module a::inner
    go(ints -> int go(int*)
    shown::top -> module a::shown
    top() ? 1 : 0); } -> Item* top()
    stack : Stack -> main.clm:6:8-6:13
    Item kept -> main.clm:7:10-7:14
    kept; } -> main.clm:9:10-9:14
    top(); }
    }

    int f -> main.clm:11:11-11:14
    Item* item) { return item -> main.clm:2:10-2:14
    stack::top() ? -> main.clm:6:8-6:13
    top() ? 1 : 0; }

    module holds -> main.clm:3:11-3:14
    Item*; -> main.clm:2:10-2:14
    top();
     -> main.clm:3:11-3:14
    inner::go -> main.clm:19:12-19:17
    go(ints -> main.clm:20:13-20:15
    shown::top -> main.clm:23:12-23:17
    top() ? 1 : 0); } -> main.clm:3:11-3:14
    stack : Stack -> main.clm:6:8-6:13
    Item kept -> main.clm:7:10-7:14
    kept; } -> main.clm:9:10-9:14
    top(); }
    }

    int f -> main.clm:11:11-11:14
    Item* item) { return item -> main.clm:7:10-7:14
    stack::top() ? -> main.clm:6:8-6:13
    top() ? 1 : 0; }

    module holds -> main.clm:11:11-11:14
    Item*; -> main.clm:2:10-2:14
    top();
     -> main.clm:3:11-3:14
    inner::go -> main.clm:19:12-19:17
    go(ints -> main.clm:20:13-20:15
    shown::top -> main.clm:23:12-23:17
    top() ? 1 : 0); } -> main.clm:28:15-28:18
    |}]

let%expect_test "in a module that the interface declares" =
  let interface =
    ( "lib.clmi",
      {|module counter : {
    type Step = struct { int by; };
    int add(Step step);
};
|}
    )
  in
  let code =
    ( "lib.clm",
      {|module counter {
    int count = 0;

    int add(Step step) {
        count += step.by;
        return count;
    }
}

int seen() { return counter::count + counter::add({ 1 }); }
|}
    )
  in
  let main =
    ( "main.clm",
      {|module lib = #include "lib";
int f(lib::counter::Step step) { return lib::counter::add(step); }
|}
    )
  in
  let places =
    [
      place "main.clm" "counter::Step";
      place "main.clm" "Step step";
      place "main.clm" "add(step)";
      place "lib.clm" "counter {";
      place "lib.clm" "Step step";
      place "lib.clm" "counter::add";
      place "lib.clm" "add({ 1 })";
    ]
  in
  let files = [ main; interface; code ] in
  hover files places;
  declaration files places;
  definition files places;
  [%expect
    {|
    counter::Step -> module counter
    Step step -> type Step = struct {
        int by;
    };
    add(step) -> int add(Step)
    counter { -> module counter
    Step step -> type Step = struct {
        int by;
    };
    counter::add -> module counter
    add({ 1 }) -> int add(Step)
    counter::Step -> lib.clmi:1:8-1:15
    Step step -> lib.clmi:2:10-2:14
    add(step) -> lib.clmi:3:9-3:12
    counter { -> lib.clm:1:8-1:15
    Step step -> lib.clmi:2:10-2:14
    counter::add -> lib.clm:1:8-1:15
    add({ 1 }) -> lib.clm:4:9-4:12
    counter::Step -> lib.clm:1:8-1:15
    Step step -> lib.clmi:2:10-2:14
    add(step) -> lib.clm:4:9-4:12
    counter { -> lib.clm:1:8-1:15
    Step step -> lib.clmi:2:10-2:14
    counter::add -> lib.clm:1:8-1:15
    add({ 1 }) -> lib.clm:4:9-4:12
    |}]

let%expect_test "a module that an interface declares, defined elsewhere" =
  let interface = "module type S {\n    int f();\n}\n\nmodule m : S;\n" in
  let files defined_as =
    [
      ( "main.clm",
        {|module a = #include "a";
int main() { return a::m::f(); }
|} );
      ("a.clmi", interface);
      ("b.clmi", interface);
      ("a.clm", "module b = #include \"b\";\nmodule m = b::m;\n");
      ("b.clm", "module a = #include \"a\";\n" ^ defined_as);
    ]
  in
  let places = [ place "main.clm" "m::f"; place "main.clm" "f();" ] in
  definition
    (files "\nmodule m {\n    int n = 0;\n\n    int f() { return n; }\n}\n")
    places;
  [%expect {|
    m::f -> b.clm:3:8-3:9
    f(); -> b.clm:6:9-6:10
    |}];
  (* Neither file defines it. *)
  definition (files "module m = a::m;\n") places;
  [%expect {|
    m::f -> a.clmi:5:8-5:9
    f(); -> b.clmi:2:9-2:10
    |}]

let%expect_test "through several modules to the code" =
  let files =
    [
      ( "main.clm",
        {|module lib = #include "lib";

module type Counter {
    type Step;
    int next();
}

module one : Counter {
    type Step = int;

    int next() { return 1; }
}

module two : Counter = one;

module three : Counter = two;

module outer {
    module inner : Counter = three;
}

module mine = lib::maker(lib::far);

int main() {
    one::Step step = 0;
    return one::next()
        + two::next()
        + three::next()
        + outer::inner::next()
        + lib::counter::add(1)
        + lib::far::add(1)
        + lib::made::add(1)
        + mine::add(step);
}
|}
      );
      ( "lib.clmi",
        {|module type Adder { int add(int n); }

module counter : Adder;

module far : Adder;

module made : Adder;

module maker(elem : Adder) : Adder;
|}
      );
      ( "lib.clm",
        {|module impl = #include "impl";

module counter {
    int count = 0;

    int add(int n) {
        count += n;
        return count;
    }
}

module far = impl;

module maker(e : Adder) : Adder {
    int add(int n) { return e::add(n) + 1; }
}

module made = maker(counter);
|}
      );
      ( "impl.clm",
        {|int count = 0;

int add(int n) {
    count += n;
    return count;
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "next()\n        + two";
      place "main.clm" "next()\n        + three";
      place "main.clm" "next()\n        + outer";
      place "main.clm" "next()\n        + lib";
      place "main.clm" "add(1)\n        + lib::far";
      place "main.clm" "add(1)\n        + lib::made";
      place "main.clm" "add(1)\n        + mine";
      place "main.clm" "add(step)";
    ]
  in
  declaration files places;
  [%expect
    {|
    next()
            + two -> main.clm:5:9-5:13
    next()
            + three -> main.clm:5:9-5:13
    next()
            + outer -> main.clm:5:9-5:13
    next()
            + lib -> main.clm:5:9-5:13
    add(1)
            + lib::far -> lib.clmi:1:25-1:28
    add(1)
            + lib::made -> lib.clmi:1:25-1:28
    add(1)
            + mine -> lib.clmi:1:25-1:28
    add(step) -> lib.clmi:1:25-1:28
    |}];
  definition files places;
  [%expect
    {|
    next()
            + two -> main.clm:11:9-11:13
    next()
            + three -> main.clm:11:9-11:13
    next()
            + outer -> main.clm:11:9-11:13
    next()
            + lib -> main.clm:11:9-11:13
    add(1)
            + lib::far -> lib.clm:6:9-6:12
    add(1)
            + lib::made -> impl.clm:3:5-3:8
    add(1)
            + mine -> lib.clm:15:9-15:12
    add(step) -> lib.clm:15:9-15:12
    |}];
  (* `a.clm` and `b.clm` define the module as each other. *)
  let files =
    [
      ( "circle.clm",
        {|module a = #include "a";

int main() { return a::m::get(); }
|} );
      ("a.clmi", {|module m : { int get(); };
|});
      ("a.clm", {|module b = #include "b";

module m = b::m;
|});
      ("b.clmi", {|module m : { int get(); };
|});
      ("b.clm", {|module a = #include "a";

module m = a::m;
|});
    ]
  in
  let places = [ place "circle.clm" "m::get"; place "circle.clm" "get" ] in
  declaration files places;
  [%expect {|
    m::get -> a.clmi:1:8-1:9
    get -> a.clmi:1:18-1:21
    |}];
  definition files places;
  [%expect {|
    m::get -> a.clmi:1:8-1:9
    get -> b.clmi:1:18-1:21
    |}]
