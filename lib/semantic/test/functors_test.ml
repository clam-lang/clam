open Places

let%expect_test "in the body of a functor" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module pick(elem : Ord) {
    elem::Key larger(elem::Key a, elem::Key b) {
        elem::Key best = a;
        if (elem::compare(b, a) > 0) best = b;
        return best;
    }
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "best;";
      place "main.clm" "a;";
      place "main.clm" "compare(b";
      place "main.clm" "pick(";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    best; -> Key best
    a; -> Key a
    compare(b -> int compare(Key, Key)
    pick( -> nothing
    best; -> main.clm:8:19-8:23
    a; -> main.clm:7:32-7:33
    compare(b -> main.clm:3:9-3:16
    pick( -> nothing
    |}]

let%expect_test "in a functor that a functor of a parameter makes" =
  let files =
    [
      ( "main.clm",
        {|module sigs = #include "sigs";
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
|}
      );
      ( "sigs.clm",
        {|module type Any { type Key; }

module type Makes {
    module outer(elem : Any) : {
        module inner(other : Any) : { int count(int start); };
    };
}
|}
      );
      ( "coll.clm",
        {|module sigs = #include "sigs";

module outer(e : sigs::Any) {
    module inner(o : sigs::Any) {
        int count(int start) { return start; }
    }
}
|}
      );
      ("int_key.clm", "type Key = int;\n");
    ]
  in
  let places = [ place "main.clm" "count(1"; place "main.clm" "count(2" ] in
  hover files places;
  definition files places;
  declaration files places;
  [%expect
    {|
    count(1 -> int count(int)
    count(2 -> int count(int)
    count(1 -> coll.clm:5:13-5:18
    count(2 -> coll.clm:5:13-5:18
    count(1 -> sigs.clm:5:43-5:48
    count(2 -> sigs.clm:5:43-5:48
    |}]

let%expect_test "in a module of a module with a module type" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
}

module type S {
    module order : Ord;
}

module a = #include "a";
module s : S = a;

void f(s::order::Key* k) {}
|}
      );
      ("a.clm", "module order = #include \"int_ord\";\n");
      ("int_ord.clm", "type Key = int;\n");
    ]
  in
  let places = [ place "main.clm" "order::Key"; place "main.clm" "Key* k)" ] in
  hover files places;
  definition files places;
  [%expect
    {|
    order::Key -> module s::order
    Key* k) -> type Key;
    order::Key -> int_ord.clm:1:1-1:1
    Key* k) -> int_ord.clm:1:6-1:9
    |}]

let%expect_test "in what a functor makes" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    module own : Ord = elem;

    int next(Cell* c) { return 1; }
}

module int_ord = #include "int_ord";
module b = cell(int_ord);

int f(b::Cell* c, b::own::Key* k) { return b::next(c) + c.key; }
|}
      );
      ("int_ord.clm", "type Key = int;\n");
    ]
  in
  let places =
    [
      place "main.clm" "b::Cell";
      place "main.clm" "Cell* c, b";
      place "main.clm" "Key* k";
      place "main.clm" "next(c)";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    b::Cell -> module b
    Cell* c, b -> type Cell = struct {
        int key;
    };
    Key* k -> type Key;
    next(c) -> int next(Cell*)
    b::Cell -> main.clm:13:8-13:9
    Cell* c, b -> main.clm:6:10-6:14
    Key* k -> int_ord.clm:1:6-1:9
    next(c) -> main.clm:9:9-9:13
    |}]

let%expect_test "in a functor with a module type, and in what it makes" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
}

module type CellOf {
    type Key;
    type Cell;
    type Pair = struct { Cell* a; };

    module order : Ord;

    Cell* first(Pair* pair);
}

module cell(elem : Ord) : CellOf<Key = elem::Key> {
    type Key = elem::Key;
    type Cell = struct { Key*? key; };

    module order = elem;

    Cell* chosen(Pair* two) { return two.a; }

    Cell* first(Pair* pair) { return chosen(pair); }
}

module int_ord = #include "int_ord";
module b = cell(int_ord);

b::Cell* f(b::Pair* pair, b::order::Key* k) { return b::first(pair); }
|}
      );
      ("int_ord.clm", "type Key = int;\n");
    ]
  in
  let places =
    [
      place "main.clm" "elem::Key>";
      place "main.clm" "Key> {";
      place "main.clm" "Pair* two";
      place "main.clm" "Cell* f(b";
      place "main.clm" "Pair* pair, b";
      place "main.clm" "order::Key* k";
      place "main.clm" "Key* k)";
      place "main.clm" "first(pair)";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    elem::Key> -> module elem
    Key> { -> type Key;
    Pair* two -> type Pair = struct {
        Cell* a;
    };
    Cell* f(b -> type Cell;
    Pair* pair, b -> type Pair = struct {
        Cell* a;
    };
    order::Key* k -> module b::order
    Key* k) -> type Key;
    first(pair) -> Cell* first(Pair*)
    elem::Key> -> main.clm:15:13-15:17
    Key> { -> main.clm:2:10-2:13
    Pair* two -> main.clm:8:10-8:14
    Cell* f(b -> main.clm:17:10-17:14
    Pair* pair, b -> main.clm:8:10-8:14
    order::Key* k -> int_ord.clm:1:1-1:1
    Key* k) -> int_ord.clm:1:6-1:9
    first(pair) -> main.clm:23:11-23:16
    |}]

let%expect_test "in what the functor of another file makes" =
  let files =
    [
      ( "main.clm",
        {|module coll = #include "coll";
module int_ord = #include "int_ord";
module b = coll::cell(int_ord);
module other = coll::cell;
module c = other(b::own);
module again = b;

int f(b::Cell* c, b::own::Key* k) { return b::own::compare(1, 2); }
int g(b::copy::Key k) { return b::copy::compare(k, 2); }
|}
      );
      ( "coll.clm",
        {|module type Ord {
    type Key;
    int compare(int a, int b);
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    module own : Ord = elem;
    module copy = elem;
}
|}
      );
      ( "int_ord.clm",
        "type Key = int;\n\nint compare(int a, int b) { return a - b; }\n" );
    ]
  in
  let places =
    [
      place "main.clm" "coll::cell(";
      place "main.clm" "cell(int_ord)";
      place "main.clm" "int_ord);";
      place "main.clm" "cell;";
      place "main.clm" "other(";
      place "main.clm" "own);";
      place "main.clm" "b;";
      place "main.clm" "Cell* c, b";
      place "main.clm" "own::compare";
      place "main.clm" "compare(1";
      place "main.clm" "copy::Key k)";
      place "main.clm" "Key k)";
      place "main.clm" "compare(k";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    coll::cell( -> module coll
    cell(int_ord) -> module cell(elem : Ord)
    int_ord); -> module int_ord
    cell; -> module cell(elem : Ord)
    other( -> module cell(elem : Ord)
    own); -> module b::own
    b; -> module b
    Cell* c, b -> type Cell = struct {
        int key;
    };
    own::compare -> module b::own
    compare(1 -> int compare(int, int)
    copy::Key k) -> module b::copy
    Key k) -> type Key = int;
    compare(k -> int compare(int, int)
    coll::cell( -> coll.clm:1:1-1:1
    cell(int_ord) -> coll.clm:6:8-6:12
    int_ord); -> int_ord.clm:1:1-1:1
    cell; -> coll.clm:6:8-6:12
    other( -> coll.clm:6:8-6:12
    own); -> int_ord.clm:1:1-1:1
    b; -> main.clm:3:8-3:9
    Cell* c, b -> coll.clm:7:10-7:14
    own::compare -> int_ord.clm:1:1-1:1
    compare(1 -> int_ord.clm:3:5-3:12
    copy::Key k) -> int_ord.clm:1:1-1:1
    Key k) -> int_ord.clm:1:6-1:9
    compare(k -> int_ord.clm:3:5-3:12
    |}]

let%expect_test "in what a functor makes in its body" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
}

module sorted(elem : Ord) {
    type Set = struct { elem::Key* key; };

    int size(Set* set) { return 1; }
}

module map(elem : Ord) {
    module keys = sorted(elem);

    int size(keys::Set* k) { return keys::size(k); }
}

module int_ord = #include "int_ord";
module a = map(int_ord);

int f(a::keys::Set* o) { return a::keys::size(o); }
|}
      );
      ("int_ord.clm", "type Key = int;\n");
    ]
  in
  let places =
    [
      place "main.clm" "Set* k)";
      place "main.clm" "size(k)";
      place "main.clm" "keys::Set* o)";
      place "main.clm" "Set* o)";
      place "main.clm" "keys::size(o)";
      place "main.clm" "size(o)";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    Set* k) -> type Set = struct {
        Key* key;
    };
    size(k) -> int size(Set*)
    keys::Set* o) -> module a::keys
    Set* o) -> type Set = struct {
        int* key;
    };
    keys::size(o) -> module a::keys
    size(o) -> int size(Set*)
    Set* k) -> main.clm:6:10-6:13
    size(k) -> main.clm:8:9-8:13
    keys::Set* o) -> main.clm:12:12-12:16
    Set* o) -> main.clm:6:10-6:13
    keys::size(o) -> main.clm:12:12-12:16
    size(o) -> main.clm:8:9-8:13
    |}]

let%expect_test "in a functor in a functor, and in what it makes" =
  let main =
    {|module coll = #include "coll";
module int_ord = #include "int_ord";
module a = coll::outer(int_ord);
module p = a::inner(int_ord);
int main() {
    p::Pair pair = { { 1 }, 2 };
    return p::bump(&pair) + a::own::bump(&pair) + a::count;
}
|}
  in
  let coll =
    {|module type Ord { type Key; }
module outer(elem : Ord) {
    type Id = struct { elem::Key key; };
    int count = 0;
    module inner(other : Ord) {
        type Pair = struct { Id id; other::Key value; };
        int bump(Pair* pair) { return ++count; }
    }
    module own = inner(elem);
}
|}
  in
  let files =
    [
      ("main.clm", main);
      ("coll.clm", coll);
      ("int_ord.clm", "type Key = int;\n");
    ]
  in
  let places =
    [
      place "main.clm" "inner(int_ord)";
      place "main.clm" "Pair pair";
      place "main.clm" "bump(&pair) + a::own";
      place "main.clm" "own::bump";
      place "main.clm" "bump(&pair) + a::count";
      place "main.clm" "count;";
      place "coll.clm" "Id id";
      place "coll.clm" "other::Key";
      place "coll.clm" "Key value";
      place "coll.clm" "count; }";
      place "coll.clm" "inner(elem)";
      place "coll.clm" "elem);";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    inner(int_ord) -> module inner(other : Ord)
    Pair pair -> type Pair = struct {
        Id id;
        int value;
    };
    bump(&pair) + a::own -> int bump(Pair*)
    own::bump -> module a::own
    bump(&pair) + a::count -> int bump(Pair*)
    count; -> int count
    Id id -> type Id = struct {
        Key key;
    };
    other::Key -> module other
    Key value -> type Key;
    count; } -> int count
    inner(elem) -> module inner(other : Ord)
    elem); -> module elem
    inner(int_ord) -> coll.clm:5:12-5:17
    Pair pair -> coll.clm:6:14-6:18
    bump(&pair) + a::own -> coll.clm:7:13-7:17
    own::bump -> coll.clm:9:12-9:15
    bump(&pair) + a::count -> coll.clm:7:13-7:17
    count; -> coll.clm:4:9-4:14
    Id id -> coll.clm:3:10-3:12
    other::Key -> coll.clm:5:18-5:23
    Key value -> coll.clm:1:24-1:27
    count; } -> coll.clm:4:9-4:14
    inner(elem) -> coll.clm:5:12-5:17
    elem); -> coll.clm:2:14-2:18
    |}]

let%expect_test "a functor that a module type declares" =
  let files =
    [
      ( "main.clm",
        {|module sigs = #include "sigs";
module coll = #include "coll";
module int_ord = #include "int_ord";
module c : sigs::Collections = coll;
module a = c::max(int_ord);

int f(a::Held* h) { return a::max(1, 2); }
|}
      );
      ( "sigs.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module type MaxOf {
    type Key;
    type Held;
    Key max(Key a, Key b);
}
module type Collections {
    module max(elem : Ord) : MaxOf<Key = elem::Key>;
}
|}
      );
      ( "coll.clm",
        {|module sigs = #include "sigs";
module max(e : sigs::Ord) {
    type Key = e::Key;
    type Held = struct { int n; };
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
}
|}
      );
      ( "int_ord.clm",
        "type Key = int;\n\nint compare(int a, int b) { return a - b; }\n" );
    ]
  in
  let places =
    [
      place "main.clm" "max(int_ord)";
      place "main.clm" "Held*";
      place "main.clm" "max(1";
      place "sigs.clm" "elem::Key>";
      place "sigs.clm" "Key>;";
    ]
  in
  hover files places;
  [%expect
    {|
    max(int_ord) -> module max(elem : Ord)
    Held* -> type Held;
    max(1 -> int max(int, int)
    elem::Key> -> module elem
    Key>; -> type Key;
    |}];
  definition files places;
  [%expect
    {|
    max(int_ord) -> coll.clm:2:8-2:11
    Held* -> coll.clm:4:10-4:14
    max(1 -> coll.clm:5:9-5:12
    elem::Key> -> sigs.clm:11:16-11:20
    Key>; -> sigs.clm:2:10-2:13
    |}]

let%expect_test "a functor of a parameter" =
  let files =
    [
      ( "main.clm",
        {|module sigs = #include "sigs";
module coll = #include "coll";
module int_ord = #include "int_ord";
module use(c : sigs::Collections) {
    module ints = c::max(int_ord);
    module pick = c::max;
    ints::Held* same(ints::Held* held) { return held; }
}
module a = use(coll);
module picked = a::pick(int_ord);

int f(a::ints::Held* h) { return a::ints::max(1, 2) + picked::max(3, 4); }
|}
      );
      ( "sigs.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module type MaxOf {
    type Key;
    type Held;
    Key max(Key a, Key b);
}
module type Collections {
    module max(elem : Ord) : MaxOf<Key = elem::Key>;
}
|}
      );
      ( "coll.clm",
        {|module sigs = #include "sigs";
module max(e : sigs::Ord) {
    type Key = e::Key;
    type Held = struct { int n; };
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
}
|}
      );
      ( "int_ord.clm",
        "type Key = int;\n\nint compare(int a, int b) { return a - b; }\n" );
    ]
  in
  let places =
    [
      place "main.clm" "max(int_ord)";
      place "main.clm" "max;";
      place "main.clm" "Held* same";
      place "main.clm" "pick(int_ord)";
      place "main.clm" "Held* h)";
      place "main.clm" "max(1";
      place "main.clm" "max(3";
    ]
  in
  hover files places;
  [%expect
    {|
    max(int_ord) -> module max(elem : Ord)
    max; -> module max(elem : Ord)
    Held* same -> type Held;
    pick(int_ord) -> module max(elem : Ord)
    Held* h) -> type Held = struct {
        int n;
    };
    max(1 -> int max(int, int)
    max(3 -> int max(int, int)
    |}];
  definition files places;
  [%expect
    {|
    max(int_ord) -> sigs.clm:11:12-11:15
    max; -> sigs.clm:11:12-11:15
    Held* same -> sigs.clm:7:10-7:14
    pick(int_ord) -> coll.clm:2:8-2:11
    Held* h) -> coll.clm:4:10-4:14
    max(1 -> coll.clm:5:9-5:12
    max(3 -> coll.clm:5:9-5:12
    |}]

let%expect_test "a functor that an interface declares" =
  let files =
    [
      ( "main.clm",
        {|module coll = #include "coll";
module int_ord = #include "int_ord";
module b = coll::max(int_ord);

int f(b::Held* h) { return b::max(1, 2); }
|}
      );
      ( "coll.clmi",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module type MaxOf {
    type Key;
    type Held;
    Key max(Key a, Key b);
}
module max(elem : Ord) : MaxOf<Key = elem::Key>;
|}
      );
      ( "coll.clm",
        {|module int_ord = #include "int_ord";
module max(e : Ord) : MaxOf<Key = e::Key> {
    type Key = e::Key;
    type Held = struct { int n; };
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
}
module own = max(int_ord);
|}
      );
      ( "int_ord.clm",
        "type Key = int;\n\nint compare(int a, int b) { return a - b; }\n" );
    ]
  in
  let places =
    [
      place "main.clm" "max(int_ord)";
      place "main.clm" "Held*";
      place "main.clm" "max(1";
      place "coll.clmi" "Ord) :";
      place "coll.clmi" "elem::Key>";
      place "coll.clmi" "Key>;";
      place "coll.clm" "Ord) :";
      place "coll.clm" "e::Key>";
      place "coll.clm" "Key> {";
      place "coll.clm" "e::Key;";
      place "coll.clm" "compare(a";
      place "coll.clm" "Key a, Key b)";
      place "coll.clm" "max(Key";
      place "coll.clm" "max(int_ord)";
    ]
  in
  hover files places;
  [%expect
    {|
    max(int_ord) -> module max(elem : Ord)
    Held* -> type Held;
    max(1 -> int max(int, int)
    Ord) : -> module type Ord
    elem::Key> -> module elem
    Key>; -> type Key;
    Ord) : -> module type Ord
    e::Key> -> module e
    Key> { -> type Key;
    e::Key; -> module e
    compare(a -> int compare(Key, Key)
    Key a, Key b) -> type Key = e::Key;
    max(Key -> Key max(Key, Key)
    max(int_ord) -> module max(e : Ord)
    |}];
  declaration files places;
  [%expect
    {|
    max(int_ord) -> coll.clmi:10:8-10:11
    Held* -> coll.clmi:7:10-7:14
    max(1 -> coll.clmi:8:9-8:12
    Ord) : -> coll.clmi:1:13-1:16
    elem::Key> -> coll.clmi:10:12-10:16
    Key>; -> coll.clmi:2:10-2:13
    Ord) : -> coll.clmi:1:13-1:16
    e::Key> -> coll.clm:2:12-2:13
    Key> { -> coll.clmi:2:10-2:13
    e::Key; -> coll.clm:2:12-2:13
    compare(a -> coll.clmi:3:9-3:16
    Key a, Key b) -> coll.clm:3:10-3:13
    max(Key -> coll.clm:5:9-5:12
    max(int_ord) -> coll.clmi:10:8-10:11
    |}];
  definition files places;
  [%expect
    {|
    max(int_ord) -> coll.clm:2:8-2:11
    Held* -> coll.clm:4:10-4:14
    max(1 -> coll.clm:5:9-5:12
    Ord) : -> coll.clmi:1:13-1:16
    elem::Key> -> coll.clmi:10:12-10:16
    Key>; -> coll.clmi:2:10-2:13
    Ord) : -> coll.clmi:1:13-1:16
    e::Key> -> coll.clm:2:12-2:13
    Key> { -> coll.clmi:2:10-2:13
    e::Key; -> coll.clm:2:12-2:13
    compare(a -> coll.clmi:3:9-3:16
    Key a, Key b) -> coll.clm:3:10-3:13
    max(Key -> coll.clm:5:9-5:12
    max(int_ord) -> coll.clm:2:8-2:11
    |}]

let%expect_test "a name in a functor hides one of the file" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module elem = #include "int_ord";
type Cell = int;
int checks = 7;

module cell(elem : Ord, same : Ord<Key = elem::Key>) {
    type Cell = struct { elem::Key key; };
    int checks = 0;
    module copy = elem;
    bool holds(Cell* c, copy::Key k) {
        checks++;
        return elem::compare(c.key, k) == 0;
    }
}

int after(Cell c) { return c + checks + elem::compare(1, 2); }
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
      place "main.clm" "elem::Key>";
      place "main.clm" "elem::Key key";
      place "main.clm" "Cell* c";
      place "main.clm" "copy::Key k";
      place "main.clm" "Key k)";
      place "main.clm" "copy = elem";
      place "main.clm" "checks++";
      place "main.clm" "elem::compare(c";
      place "main.clm" "Cell c";
      place "main.clm" "elem::compare(1";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    elem::Key> -> module elem
    elem::Key key -> module elem
    Cell* c -> type Cell = struct {
        Key key;
    };
    copy::Key k -> module copy
    Key k) -> type Key;
    copy = elem -> module copy
    checks++ -> int checks
    elem::compare(c -> module elem
    Cell c -> type Cell = int;
    elem::compare(1 -> module int_ord
    elem::Key> -> main.clm:10:13-10:17
    elem::Key key -> main.clm:10:13-10:17
    Cell* c -> main.clm:11:10-11:14
    copy::Key k -> main.clm:10:13-10:17
    Key k) -> main.clm:2:10-2:13
    copy = elem -> main.clm:10:13-10:17
    checks++ -> main.clm:12:9-12:15
    elem::compare(c -> main.clm:10:13-10:17
    Cell c -> main.clm:7:6-7:10
    elem::compare(1 -> int_ord.clm:1:1-1:1
    |}]

let%expect_test "a functor of a module type, and the code behind it" =
  let files =
    [
      ( "sigs.clm",
        {|module type Any { type Key; }

module type Boxes {
    module box(elem : Any) : { int size(elem::Key* key); };
}
|}
      );
      ( "main.clm",
        {|module sigs = #include "sigs";
module lib = #include "lib";
module ints = #include "ints";

module own : sigs::Boxes {
    module box(e : sigs::Any) {
        int size(e::Key* key) { return 1; }
    }
}

module again : sigs::Boxes = own;
module theirs : sigs::Boxes = lib::boxes;

module a = again::box(ints);
module b = theirs::box(ints);
module c = lib::boxes::box(ints);

module use(m : sigs::Boxes) {
    module d = m::box(ints);
}
|}
      );
      ( "lib.clmi",
        {|module sigs = #include "sigs";

module boxes : sigs::Boxes;
|} );
      ( "lib.clm",
        {|module boxes {
    module box(k : sigs::Any) {
        int size(k::Key* key) { return 2; }
    }
}
|}
      );
      ("ints.clm", {|type Key = int;
|});
    ]
  in
  let places =
    [
      place "main.clm" "box(ints);";
      place "main.clm" "box(ints);" ~nth:1;
      place "main.clm" "box(ints);" ~nth:2;
      place "main.clm" "box(ints);" ~nth:3;
    ]
  in
  declaration files places;
  [%expect
    {|
    box(ints); -> sigs.clm:4:12-4:15
    box(ints); -> sigs.clm:4:12-4:15
    box(ints); -> sigs.clm:4:12-4:15
    box(ints); -> sigs.clm:4:12-4:15
    |}];
  definition files places;
  [%expect
    {|
    box(ints); -> main.clm:6:12-6:15
    box(ints); -> lib.clm:2:12-2:15
    box(ints); -> lib.clm:2:12-2:15
    box(ints); -> sigs.clm:4:12-4:15
    |}]

let%expect_test "what a functor makes with a functor of its parameter" =
  let files =
    [
      ( "sigs.clm",
        {|module type Any { type Key; }

module type CellOf {
    type Cell;
    Cell*? none();
}

module type Maker {
    module make(elem : Any) : CellOf;
    int limit();
}
|}
      );
      ( "lib.clmi",
        {|module sigs = #include "sigs";

module tools : sigs::Maker;

module apply(m : sigs::Maker, elem : sigs::Any) : {
    module made : sigs::CellOf;
    module same : sigs::Maker;
};
|}
      );
      ( "lib.clm",
        {|module tools {
    module make(e : sigs::Any) {
        type Cell = struct { e::Key key; };
        Cell*? none() { return nullptr; }
    }

    int limit() { return 1; }
}

module apply(maker : sigs::Maker, e : sigs::Any) {
    module made = maker::make(e);
    module same = maker;
}
|}
      );
      ( "main.clm",
        {|module sigs = #include "sigs";
module lib = #include "lib";

module keys { type Key = int; }

module local : sigs::Maker {
    module make(e : sigs::Any) {
        type Cell = int;
        Cell*? none() { return nullptr; }
    }

    int limit() { return 2; }
}

module direct = lib::tools::make(keys);
module theirs = lib::apply(lib::tools, keys);
module ours = lib::apply(local, keys);

module twice(m : sigs::Maker) {
    module once = lib::apply(m, keys);
}

module deep = twice(local);
module again = lib::apply(theirs::same, keys);
module four = again::same::make(keys);

int main() {
    direct::Cell*? a = direct::none();
    theirs::made::Cell*? b = theirs::made::none();
    ours::made::Cell*? c = ours::made::none();
    deep::once::made::Cell*? d = deep::once::made::none();
    again::made::Cell*? e = again::made::none();
    four::Cell*? f = four::none();
    return again::same::limit() + ours::same::limit() + deep::once::same::limit();
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "Cell*? a";
      place "main.clm" "Cell*? b";
      place "main.clm" "Cell*? c";
      place "main.clm" "Cell*? d";
      place "main.clm" "Cell*? e";
      place "main.clm" "Cell*? f";
      place "main.clm" "none();";
      place "main.clm" "none();" ~nth:1;
      place "main.clm" "none();" ~nth:2;
      place "main.clm" "none();" ~nth:3;
      place "main.clm" "none();" ~nth:4;
      place "main.clm" "none();" ~nth:5;
      place "main.clm" "limit() + ours";
      place "main.clm" "limit() + deep";
      place "main.clm" "limit();";
      place "main.clm" "same::limit() + ours";
      place "main.clm" "same::limit() + deep";
      place "main.clm" "same::limit();";
      place "main.clm" "make(keys);";
      place "main.clm" "make(keys);" ~nth:1;
    ]
  in
  declaration files places;
  [%expect
    {|
    Cell*? a -> sigs.clm:4:10-4:14
    Cell*? b -> sigs.clm:4:10-4:14
    Cell*? c -> sigs.clm:4:10-4:14
    Cell*? d -> sigs.clm:4:10-4:14
    Cell*? e -> sigs.clm:4:10-4:14
    Cell*? f -> sigs.clm:4:10-4:14
    none(); -> sigs.clm:5:12-5:16
    none(); -> sigs.clm:5:12-5:16
    none(); -> sigs.clm:5:12-5:16
    none(); -> sigs.clm:5:12-5:16
    none(); -> sigs.clm:5:12-5:16
    none(); -> sigs.clm:5:12-5:16
    limit() + ours -> sigs.clm:10:9-10:14
    limit() + deep -> sigs.clm:10:9-10:14
    limit(); -> sigs.clm:10:9-10:14
    same::limit() + ours -> lib.clmi:7:12-7:16
    same::limit() + deep -> lib.clmi:7:12-7:16
    same::limit(); -> lib.clmi:7:12-7:16
    make(keys); -> sigs.clm:9:12-9:16
    make(keys); -> sigs.clm:9:12-9:16
    |}];
  definition files places;
  [%expect
    {|
    Cell*? a -> lib.clm:3:14-3:18
    Cell*? b -> lib.clm:3:14-3:18
    Cell*? c -> main.clm:8:14-8:18
    Cell*? d -> main.clm:8:14-8:18
    Cell*? e -> lib.clm:3:14-3:18
    Cell*? f -> lib.clm:3:14-3:18
    none(); -> lib.clm:4:16-4:20
    none(); -> lib.clm:4:16-4:20
    none(); -> main.clm:9:16-9:20
    none(); -> main.clm:9:16-9:20
    none(); -> lib.clm:4:16-4:20
    none(); -> lib.clm:4:16-4:20
    limit() + ours -> lib.clm:7:9-7:14
    limit() + deep -> main.clm:12:9-12:14
    limit(); -> main.clm:12:9-12:14
    same::limit() + ours -> lib.clm:1:8-1:13
    same::limit() + deep -> main.clm:6:8-6:13
    same::limit(); -> main.clm:6:8-6:13
    make(keys); -> lib.clm:2:12-2:16
    make(keys); -> lib.clm:2:12-2:16
    |}]

let%expect_test "functors that lead back to each other through a parameter" =
  let files =
    [
      ( "sigs.clm",
        {|module type Any { type Key; }

module type Sized { int size(); }

module type CellOf { module part : Sized; }

module type Maker { module make(elem : Any) : CellOf; }
|}
      );
      ( "lib.clmi",
        {|module sigs = #include "sigs";

module apply(m : sigs::Maker, e : sigs::Any) : sigs::CellOf;

module first : sigs::Maker;

module second : sigs::Maker;
|}
      );
      ( "lib.clm",
        {|module other = #include "other";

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
|}
      );
      ( "other.clmi",
        {|module sigs = #include "sigs";

module same : sigs::Maker;
|} );
      ("other.clm", {|module lib = #include "lib";
module same = lib::first;
|});
      ( "main.clm",
        {|module lib = #include "lib";

module keys { type Key = int; }

module start = lib::apply(lib::second, keys);

int main() {
    return start::part::size();
}
|}
      );
    ]
  in
  let places =
    [ place "main.clm" "part::size();"; place "main.clm" "size();" ]
  in
  definition files places;
  [%expect
    {|
    part::size(); -> sigs.clm:5:29-5:33
    size(); -> sigs.clm:3:25-3:29
    |}]

let%expect_test "a second name for a parameter in the body of a functor" =
  let files =
    [
      ( "main.clm",
        {|module type Any {
    type Key;
    module type Boxes;
    module box : Boxes;
}

module type CellOf { int size(); }

module type Maker { module make(elem : Any) : CellOf; }

module keys {
    type Key = int;
    module type Boxes { int depth; }
    module box { int depth = 1; }
}

module tools : Maker {
    module make(e : Any) {
        int size() { return 1; }
    }
}

module apply(m : Maker, elem : Any) {
    module made = m::make(elem);
    module copy = elem;
    module maker = m;
}

module twice(m : Maker) {
    module once = apply(m, keys);
}

module a = apply(tools, keys);
module b = twice(tools);
module direct = tools::make(keys);
module again = a::maker::make(a::copy);

keys::Key key = 1;
a::copy::Key other = 2;

int main() {
    return a::made::size() + b::once::made::size() + direct::size() + again::size() - 4;
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "Key = int";
      place "main.clm" "Boxes {";
      place "main.clm" "make(keys)";
      place "main.clm" "make(a::copy)";
      place "main.clm" "copy);";
      place "main.clm" "Key key";
      place "main.clm" "Key other";
      place "main.clm" "copy::Key other";
      place "main.clm" "size() + b";
      place "main.clm" "size() + direct";
      place "main.clm" "size() + again";
      place "main.clm" "size() - 4";
    ]
  in
  declaration files places;
  [%expect
    {|
    Key = int -> main.clm:12:10-12:13
    Boxes { -> main.clm:13:17-13:22
    make(keys) -> main.clm:9:28-9:32
    make(a::copy) -> main.clm:9:28-9:32
    copy); -> main.clm:25:12-25:16
    Key key -> main.clm:12:10-12:13
    Key other -> main.clm:12:10-12:13
    copy::Key other -> main.clm:25:12-25:16
    size() + b -> main.clm:7:26-7:30
    size() + direct -> main.clm:7:26-7:30
    size() + again -> main.clm:7:26-7:30
    size() - 4 -> main.clm:7:26-7:30
    |}];
  definition files places;
  [%expect
    {|
    Key = int -> main.clm:12:10-12:13
    Boxes { -> main.clm:13:17-13:22
    make(keys) -> main.clm:18:12-18:16
    make(a::copy) -> main.clm:18:12-18:16
    copy); -> main.clm:11:8-11:12
    Key key -> main.clm:12:10-12:13
    Key other -> main.clm:12:10-12:13
    copy::Key other -> main.clm:11:8-11:12
    size() + b -> main.clm:19:13-19:17
    size() + direct -> main.clm:19:13-19:17
    size() + again -> main.clm:19:13-19:17
    size() - 4 -> main.clm:19:13-19:17
    |}]
