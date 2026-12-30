open Show

let%expect_test "a module with a body" =
  show {xx|module m { int x; type T; int f(); }|xx};
  [%expect
    {| (module m (body (var int x) (type T abstract) (fn f (params) int))) |}]

let%expect_test "a module ascribed a module type" =
  show {xx|module m : S { int x = 1; }|xx};
  [%expect {| (module m (: S) (body (var int (x 1)))) |}]

let%expect_test "a functor" =
  show
    {xx|module f(p : S, q : m::T) : R<K = p::Key> { int g() { return 0; } }|xx};
  [%expect
    {| (module f (: (with R (= K p::Key))) (functor (param p S) (param q m::T) (body (fn g (params) int (block (return 0)))))) |}]

let%expect_test "a functor without its body" =
  show {xx|module f(p : S) : T;|xx};
  [%expect {| (module f (: T) (functor-declared (param p S))) |}]

let%expect_test "something else after the module type" =
  show {xx|module f(p : S) : T R;
module m : T R;
module n : T|xx};
  [%expect
    {|
    t:1:21: error: expected `=`, found `R`
    t:2:14: error: expected `=`, found `R`
    t:3:13: error: expected `{` or `=`, found the end of the file
    (module f (: T) ?)
    (module m (: T) ?)
    (module n (: T) ?)
    |}]

let%expect_test "module bindings" =
  show {xx|module a = b::c;
module d : S = e;|xx};
  [%expect {|
    (module a (= b::c))
    (module d (: S) (= e))
    |}]

let%expect_test "macro invocations as module expressions" =
  show
    {xx|module tcp = #include "tcp";
module c = #include("<a.h>", "b.h");
module other = #anything;|xx};
  [%expect
    {|
    (module tcp (= (#include "tcp")))
    (module c (= (#include (expr "<a.h>") (expr "b.h"))))
    (module other (= (#anything)))
    |}]

let%expect_test "a functor application" =
  show {xx|module counts = coll::sorted_map(word_ord, m::n);|xx};
  [%expect {| (module counts (= (apply coll::sorted_map word_ord m::n))) |}]

let%expect_test "a module switch" =
  show
    {xx|module os : OS = switch (target::os) {
    case target::OS_LINUX: #include "os_linux";
    case 1 + 2: f(a);
    default: generic::os;
};|xx};
  [%expect
    {| (module os (: OS) (= (switch target::os ((case target::OS_LINUX) (#include "os_linux")) ((case (+ 1 2)) (apply f a)) (default generic::os)))) |}]

let%expect_test "a nested module switch" =
  show {xx|module m = switch (a) { default: switch (b) { case 1: x; }; };|xx};
  [%expect {| (module m (= (switch a (default (switch b ((case 1) x)))))) |}]

let%expect_test "module types" =
  show
    {xx|module type S { type Key; int compare(Key a, Key b); }
module type A = m::B;
module type C = { type T; };|xx};
  [%expect
    {|
    (module-type S (in-place (type Key abstract) (fn compare (params (param Key a) (param Key b)) int)))
    (module-type A m::B)
    (module-type C (in-place (type T abstract)))
    |}]

let%expect_test "type bindings" =
  show
    {xx|module type A = S<N = int*>;
module m : n::S<K = Vec<Vec<int>>, V = char[]> = o;|xx};
  [%expect
    {|
    (module-type A (with S (= N (ptr int))))
    (module m (: (with n::S (= K (Vec (Vec int))) (= V (slice char)))) (= o))
    |}]

let%expect_test "a module type written in place" =
  show
    {xx|module m : { type T; } { type T = int; }
module f(p : { int x; }) { }|xx};
  [%expect
    {|
    (module m (: (in-place (type T abstract))) (body (type T int)))
    (module f (functor (param p (in-place (var int x))) (body)))
    |}]

let%expect_test "nested modules and module types" =
  show
    {xx|module outer {
    module type S { module f(p : S) : T; type K; }
    module inner = other;
    [[deprecated]] module old { }
}|xx};
  [%expect
    {| (module outer (body (module-type S (in-place (module f (: T) (functor-declared (param p S))) (type K abstract))) (module inner (= other)) (module (attrs deprecated) old (body)))) |}]

let%expect_test "module declarations that are broken" =
  show
    {xx|module = a;
module m b;
module n = c
module o;
module p<T> { }
module q = { int x; };
int after;|xx};
  [%expect
    {|
    t:1:8: error: expected a module name, found `=`
    t:2:10: error: expected `=`, found `b`
    t:3:13: error: expected `;`, found `module`
    t:4:9: error: module without a body
    t:5:9: error: a module cannot have type parameters
    t:6:12: error: module body after `=`
    (module ? (= a))
    (module m ?)
    (module n (= c))
    (module o ?)
    (module p (body))
    (module q (= <error>))
    (var int after)
    |}]

let%expect_test "module switches that are broken" =
  show
    {xx|module a = switch (x) { case 1: { } case 2 b; default: c };
module d = switch (x) { };
module e = switch (x) { f; default: g; };
int after;|xx};
  [%expect
    {|
    t:1:33: error: expected a module expression in a case of a module `switch`
    t:1:44: error: expected `:`, found `b`
    t:1:58: error: expected `;`, found `}`
    t:2:25: error: expected `case` or `default`, found `}`
    t:3:25: error: expected `case` or `default`, found `f`
    (module a (= (switch x ((case 1) <error>) ((case 2) ?) (default c))))
    (module d (= (switch x)))
    (module e (= (switch x (default g))))
    (var int after)
    |}]

let%expect_test "using" =
  show
    {xx|using m::n::a; using m::{a, b}; using module m::n; using a; using m::;|xx};
  [%expect
    {|
    t:1:58: error: `using` without a module
    t:1:70: error: expected a name or `{`, found `;`
    (using m::n::a)
    (using (names m a b))
    (using (module m::n))
    (using a)
    (using m)
    |}]
