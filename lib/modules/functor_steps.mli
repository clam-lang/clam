(** How one functor leads to another, for a note of an error:

    {v
    module map(elem : Ord) { module keys = coll::sorted(elem); }

      = note: `main::map` applies `coll::sorted`

    module sorted = coll::sorted;

      = note: `main::sorted` is defined as `coll::sorted`
    v} *)

val to_functor :
  Symbol.Application.functor_ ->
  Symbol.Application.user list ->
  Symbol.Application.step list
(** [to_functor functor_ users] is how the application in a file leads to
    [functor_], from the outside. The first of [users] applies [functor_], and
    each one after it the functor of the one before. *)

val note : Symbol.Application.step -> Source.Diagnostic.note
(** [note step] says what the functor of [step] applies or is defined as, as
    above. *)

val text : Symbol.Application.functor_ -> string
(** [text functor_] is its name with that of its file, `coll::sorted`. *)
