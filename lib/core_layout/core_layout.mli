(** Finds the types in Core that are too large for C.

    `Interface` and `Check` report each type of the program that is too large,
    wherever they can see it. They cannot see all the types of an application of
    a functor:

    {v
    // many.clm
    module many(elem : Any) {
        int none() {
            elem::Key[2000000000]*? all = nullptr;
            return all == nullptr ? 0 : 1;
        }
    }

    // main.clm
    module large = many::many(bytes);         a bytes::Key has 1000000000 bytes
    v}

    `many.clm` is checked for any `Key`, so nothing is wrong there. For `main`
    there is only the `int()` of `none`, as the interface of a functor does not
    say what is in its functions. The array is there once [Mono.Instance] has
    made the code of `large`, and that is what the driver gives to {!too_large}.

    The interface does not say either what an abstract type of `large` is. The
    code need not use it, so the driver gives these types too. *)

type size =
  | Exactly of Layout.t
  | At_most of Layout.t
      (** for one with a bit-field in it: C can put several into one unit, and
          each counts as a whole one here *)

val of_type : Core.adt Symbol.Body_id.Map.t -> Core.ty -> Layout.t
(** [of_type adts ty] is the layout of [ty], where [adts] has each struct that
    is in it by value. A bit-field counts as a whole one of its type. It works
    out the layout of each such struct again in each call, so it is for a few
    types and not for all of a module. It raises for a type of which an
    [Abstract] is a part. *)

val sizes : Aggregates.t list -> size Symbol.Body_id.Map.t
(** [sizes aggregates] is the size of each struct, union and enum union in
    [aggregates], which has each after those that it has in it by value. The C
    asserts that its compiler agrees. *)

type too_large = { ty : Core.ty; reason : Size_errors.reason }

val too_large : ?also:Core.ty list -> Core.t -> too_large list
(** [too_large ~also core] is each type in the module [core] or in [also] that
    is too large, once. [core] has the structs of [also] among its [adts]. A
    type that has another one of these in it by value is not among them. *)

val zero_for_dots : Core.t -> Core.ty list
(** [zero_for_dots core] is each struct and union of size 0, once, that a
    function in [core] passes to the `...` of another. `Check` reports one that
    is written. This finds those of an application, as an `Entry` here if a
    `Key` is a [struct {}]:

    {v
    module log(elem : Any) {
        type Entry = struct { elem::Key key; };

        void add(Entry entry) {
            stdio::printf(c"%d", entry, 1);
        }
    }
    v} *)
