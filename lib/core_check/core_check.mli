(** Whether the types in Core agree, and whether its locals are used correctly.

    It is for finding mistakes in the compiler: what [Lower] makes of a checked
    module always passes, and so does what [Mono] makes of that. So a program
    cannot cause an error here. The tests run it, and `clamc
    -fverify-intermediate-code`. An error stops the compiler.

    {1 Example}

    For

    {v
    bool f(int a) {
        return a < 1;
    }
    v}

    Lower makes

    {v
    bool f(int a) {
      bool %1 = a < 1;
      return %1;
    }
    v}

    If it gave the 1 the type `long` by mistake, the text would look the same,
    but {!run} would find it:

    {v f#0: expected `int`, found `long` in `a%0 < 1` v}

    The error starts with the function, with its number in the module, and ends
    with the innermost part that is wrong. In it every name has its number, as
    `a%0`.

    {1 What it finds}

    {v
    The mistake in Core                     The start of the error
    ----------------------------------      ----------------------------------
    Types that do not agree
      return 1;  where 1 is a long          expected `int`, found `long`
      if (1) {}                             expected `bool`, found `int`
      f(1, 1);   for f(int)                 too many arguments
      (int[]){nullptr}                      expected 2 members, found 1

    Access that is lost or ignored
      *p = 1;    for a const int* p         assignment to what is `const`:
                                            `const int`
      int %9 = a;  for a volatile a         a plain read of what is `volatile`

    What only the body of a functor has
      int elem::compare(int, int);          `compare#3` is only in the body of a
        in a module                         functor

    An address that there is none of
      &s.b       for a bit-field b          a bit-field has no address
      &%8[0]                                a temporary has no address

    Locals
      { int x; x = 1; } return x;           a local that is not in scope
      int %9; return %9;                    a temporary that may have no value
      int %9 = 1; %9 = 1;                   a temporary that may already have a
                                            value
    v}

    A variable may be read before it has a value, as [Check] has looked at that.

    {1 What it does not find}

    It does not check that the label of a [Break] is in scope, or that the
    constants of a [Switch] are different. *)

(** What the Core is of. In

    {v
    module cell(elem : Ord) {
        elem::Key kept(elem::Key k) { return k; }
    }
    module a = cell(int_ord);
    v}

    [Lower] makes a [Functor_body] of `cell`, and [Mono] the code of `a` from
    it, which is a [Module].

    - In a [Functor_body], an `elem::Key` is a value. It will have a size,
      though it is not known yet which.
    - In a [Module], nothing is left of a parameter or of the body of a functor
      that is not applied: no type, also behind a pointer, no struct and no
      function or variable. One that is left is a mistake in [Mono]. *)
type subject = Module | Functor_body

val run : subject -> Core.t -> (unit, string) result
(** [run subject core] checks [core], which is a [subject]. It is [Ok ()] if the
    types in [core] agree, each local is in scope where it is used, and each
    temporary gets its value once, before it is read. Otherwise it is the first
    mistake, as text for people. *)
