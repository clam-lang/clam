(** The code of one application of a functor, made from the body of the functor.

    {v
    // coll.clm                                        // main.clm
    module cell(elem : Ord) {                          module a = coll::cell(int_ord);
        type Cell = struct { elem::Key key; };
        int checks = 0;
        bool holds(Cell* c, elem::Key k) {
            checks++;
            return elem::compare(c.key, k) == 0;
        }
    }
    v}

    `Lower` gives the body of `cell` as the Core of a module, which has the
    names of the body. {!make} writes those of `a` in their place:

    {v
    the Core of cell                         the Core of a
    -------------------------------------    -------------------------------------
    int cell::checks = 0;                    int a::checks = 0;

    bool cell::holds(Cell* c, Key k) {       bool a::holds(Cell* c, int k) {
      cell::checks = cell::checks + 1;         a::checks = a::checks + 1;
      int %2 = elem::compare(c->key, k);       int %2 = compare(c->key, k);
      bool %3 = %2 == 0;                       bool %3 = %2 == 0;
      return %3;                               return %3;
    }                                        }
    v}

    The names of the types on the left are shortened here.

    The `Cell` on the right is that of `cell(int_ord)`, and any other
    application of `cell` to `int_ord` has the same one.

    `int_ord::compare` can stand for something else again, if `int_ord` was
    given a module type. {!Lookup} follows it to the end. *)

val make :
  Lookup.t ->
  Realized.application ->
  symbols:Symbol.Supply.t ->
  Core.t ->
  Core.t
(** [make lookup application ~symbols body] is the Core of [body], a functor's,
    for [application]. It has only the structs that it uses.

    A function or a variable that the functor shows gets the symbol that the
    module with the application has for it. Any other gets a new one from
    [symbols]: one that the module type of the functor does not list, and the
    elements of [int[] all = { 4, 5 };], which have no name in the source. *)
