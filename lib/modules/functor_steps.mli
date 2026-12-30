(** How one functor leads to another, for a note of an error:

    {v
    module map(elem : Ord) { module keys = coll::sorted(elem); }

      = note: `main::map` applies `coll::sorted`

    module sorted = coll::sorted;

      = note: `main::sorted` is defined as `coll::sorted`

    module all(elem : Ord) { module ints = use(coll, elem); }

      = note: `main::all` gives `coll::sorted` to `main::use`
    v} *)

val to_functor :
  Symbol.Application.functor_ ->
  Symbol.Application.user list ->
  Symbol.Application.step list
(** [to_functor functor_ users] is how the application in a file leads to
    [functor_], from the outside. The first of [users] applies [functor_], and
    each one after it the functor of the one before. *)

val notes : Symbol.Application.step list -> Source.Diagnostic.note list
(** [notes steps] says for each of [steps] what its functor applies or is
    defined as, as above. A step between two functors of one name is left out:

    {v
    // lib.clmi
    module c : Collections;
    // lib.clm
    module c : Collections = coll;
    v}

    Here `lib::c::sorted` of the `.clmi` is defined as the one that the `.clm`
    has for `lib::c::sorted`, and that one as `coll::sorted`. *)

val text : Symbol.Application.functor_ -> string
(** [text functor_] is its name with that of its file, `coll::sorted`. *)
