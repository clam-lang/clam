open Places

let store =
  {|type Key;
type Entry = struct { int value; };
int limit;
int get(Key* key);
int missing();
extern int puts(const char* s);
|}

let store_code =
  {|type Key = struct { int id; };
int limit = 3;
int helper(int n);
int get(Key* key) { return helper(key->id); }
int helper(int n) { return n; }
|}

let user =
  {|module store = #include "store";
int f(store::Key* key, store::Entry e) {
    return store::get(key) + store::limit + store::missing();
}
|}

let in_store =
  [
    place "main.clm" "store = ";
    place "main.clm" "Key";
    place "main.clm" "Entry";
    place "main.clm" "get";
    place "main.clm" "limit";
    place "main.clm" "missing";
  ]

let%expect_test "another module, whose code is only on disk" =
  let saved = [ ("store.clm", store_code) ] in
  let files = [ ("store.clmi", store); ("main.clm", user) ] in
  let places =
    in_store @ [ place "store.clmi" "get"; place "store.clmi" "Key" ]
  in
  declaration ~saved files places;
  [%expect
    {|
    store =  -> store.clmi:1:1-1:1
    Key -> store.clmi:1:6-1:9
    Entry -> store.clmi:2:6-2:11
    get -> store.clmi:4:5-4:8
    limit -> store.clmi:3:5-3:10
    missing -> store.clmi:5:5-5:12
    get -> store.clmi:4:5-4:8
    Key -> store.clmi:1:6-1:9
    |}];
  definition ~saved files places;
  [%expect
    {|
    store =  -> store.clm:1:1-1:1
    Key -> store.clm:1:6-1:9
    Entry -> store.clmi:2:6-2:11
    get -> store.clm:4:5-4:8
    limit -> store.clm:2:5-2:10
    missing -> store.clmi:5:5-5:12
    get -> store.clm:4:5-4:8
    Key -> store.clm:1:6-1:9
    |}]

let%expect_test "in the code of a module with an interface" =
  let files = [ ("store.clmi", store); ("store.clm", store_code) ] in
  let places =
    [
      place "store.clm" "Key* key";
      place "store.clm" "get";
      place "store.clm" "helper(key";
      place "store.clm" "key->id";
    ]
  in
  declaration files places;
  [%expect
    {|
    Key* key -> store.clmi:1:6-1:9
    get -> store.clmi:4:5-4:8
    helper(key -> store.clm:3:5-3:11
    key->id -> store.clm:4:14-4:17
    |}];
  definition files places;
  [%expect
    {|
    Key* key -> store.clm:1:6-1:9
    get -> store.clm:4:5-4:8
    helper(key -> store.clm:5:5-5:11
    key->id -> store.clm:4:14-4:17
    |}]

let%expect_test "another module with no code" =
  let files = [ ("store.clmi", store); ("main.clm", user) ] in
  definition files in_store;
  [%expect
    {|
    store =  -> store.clmi:1:1-1:1
    Key -> store.clmi:1:6-1:9
    Entry -> store.clmi:2:6-2:11
    get -> store.clmi:4:5-4:8
    limit -> store.clmi:3:5-3:10
    missing -> store.clmi:5:5-5:12
    |}]

let%expect_test "another module with no interface" =
  let files = [ ("store.clm", store_code); ("main.clm", user) ] in
  declaration files in_store;
  [%expect
    {|
    store =  -> store.clm:1:1-1:1
    Key -> store.clm:1:6-1:9
    Entry -> nothing
    get -> store.clm:4:5-4:8
    limit -> store.clm:2:5-2:10
    missing -> nothing
    |}];
  definition files in_store;
  [%expect
    {|
    store =  -> store.clm:1:1-1:1
    Key -> store.clm:1:6-1:9
    Entry -> nothing
    get -> store.clm:4:5-4:8
    limit -> store.clm:2:5-2:10
    missing -> nothing
    |}]
