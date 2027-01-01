open Fixture_queries

let%expect_test "another module, whose code is only on disk" =
  check
    [ Declaration; Definition ]
    {|//- /store.clmi
type Key;
| // decl:store
//   ^^^ Key decl
type Entry = struct { int value; };
//   ^^^^^ decl:Entry def:Entry
int limit;
//  ^^^^^ decl:limit
int get(Key* key);
//  ^^^ get decl
int missing();
//  ^^^^^^^ decl:missing def:missing
extern int puts(const char* s);
//- /main.clm
module store = #include "store";
//     ^^^^^ store
int f(store::Key* key, store::Entry e) {
//           ^^^ Key
//                            ^^^^^ Entry
    return store::get(key) + store::limit + store::missing();
//                ^^^ get
//                                  ^^^^^ limit
//                                                 ^^^^^^^ missing
}
//- /store.clm closed
type Key = struct { int id; };
| // def:store
| // error: missing definition of `missing`, a function that the module's interface declares
//   ^^^ def:Key
int limit = 3;
//  ^^^^^ def:limit
int helper(int n);
int get(Key* key) { return helper(key->id); }
//  ^^^ def:get
//                                   ^^ error: invalid operator `->`
int helper(int n) { return n; }
|};
  [%expect {| |}]

let%expect_test "in the code of a module with an interface" =
  check
    [ Declaration; Definition ]
    {|//- /store.clmi
type Key;
//   ^^^ decl:Key
type Entry = struct { int value; };
int limit;
int get(Key* key);
//  ^^^ decl:get
int missing();
extern int puts(const char* s);
//- /store.clm
type Key = struct { int id; };
| // error: missing definition of `missing`, a function that the module's interface declares
//   ^^^ def:Key
int limit = 3;
int helper(int n);
//  ^^^^^^ decl:helper
int get(Key* key) { return helper(key->id); }
//  ^^^ get def
//      ^^^ Key
//           ^^^ decl:key def:key
//                         ^^^^^^ helper
//                                ^^^ key
//                                   ^^ error: invalid operator `->`
int helper(int n) { return n; }
//  ^^^^^^ def:helper
|};
  [%expect {| |}]

let%expect_test "another module with no code" =
  check [ Definition ]
    {|//- /store.clmi
type Key;
| // def:store
//   ^^^ def:Key
type Entry = struct { int value; };
//   ^^^^^ def:Entry
int limit;
//  ^^^^^ def:limit
int get(Key* key);
//  ^^^ def:get
int missing();
//  ^^^^^^^ def:missing
extern int puts(const char* s);
//- /main.clm
module store = #include "store";
//     ^^^^^ store
int f(store::Key* key, store::Entry e) {
//           ^^^ Key
//                            ^^^^^ Entry
    return store::get(key) + store::limit + store::missing();
//                ^^^ get
//                                  ^^^^^ limit
//                                                 ^^^^^^^ missing
}
|};
  [%expect {| |}]

let%expect_test "another module with no interface" =
  check
    [ Declaration; Definition ]
    {|//- /store.clm
type Key = struct { int id; };
| // decl:store def:store
//   ^^^ decl:Key def:Key
int limit = 3;
//  ^^^^^ decl:limit def:limit
int helper(int n);
int get(Key* key) { return helper(key->id); }
//  ^^^ decl:get def:get
//                                   ^^ error: invalid operator `->`
int helper(int n) { return n; }
//- /main.clm
module store = #include "store";
//     ^^^^^ store
int f(store::Key* key, store::Entry e) {
//           ^^^ Key
//                            ^^^^^ Entry
//                            ^^^^^ error: cannot find `Entry` in module `store`
    return store::get(key) + store::limit + store::missing();
//                ^^^ get
//                                  ^^^^^ limit
//                                                 ^^^^^^^ error: cannot find `missing` in module `store`
//                                                 ^^^^^^^ missing
}
|};
  [%expect {| |}]
