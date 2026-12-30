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

type abstract_type = {
  ty : Core.ty;
  adts : Core.adt Symbol.Body_id.Map.t;  (** the structs that [ty] uses *)
}
(** What a type is that the functor shows with no definition. With `cell :
    CellOf`, where `CellOf` has `type Cell;`, that is the `Cell` of `a`, and the
    struct that it is. *)

type t = {
  code : Core.t;  (** It has only the structs that it uses. *)
  abstract_types : abstract_type list;
      (** These can be types that the code does not use, but another module can:
          `a::Cell*? none = nullptr;`. *)
}

val make :
  Lookup.t -> Symbol.Instance_id.t -> Realized.application -> Core.t -> t
(** [make lookup instance_id application body] is what [application], which
    makes the module [instance_id], has for the Core [body] of its functor.

    A function or a variable that the functor shows gets the symbol that the
    module with the application has for it. Any other gets one from
    {!Symbol.instantiate}: one that the module type of the functor does not
    list, and the elements of [int[] all = { 4, 5 };], which have no name in the
    source. *)

val inside :
  Lookup.t ->
  Symbol.Instance_id.t ->
  Realized.application ->
  (Symbol.Instance_id.t * Realized.application) list
(** [inside lookup instance_id application] is what the body of the functor of
    [application] applies, as it is in the module [instance_id] that
    [application] makes. Each needs code of its own:

    {v
    module map(elem : Ord) { module keys = sorted(elem); }
    module a = map(int_ord);
    v}

    For `a` it is `sorted(int_ord)`, whose functions are those of `a::keys`. *)

val known_abstract_types :
  Lookup.t -> Realized.application -> abstract_type list
(** [known_abstract_types lookup application] is the [abstract_types] of
    [application], without those that depend on a `.clm` that was not read. It
    reads nothing, so it cannot fail. *)
