(** How one functor leads to another, for a note of an error:

    {v
    module map(elem : Ord) { module keys = coll::sorted(elem); }

      = note: `main::map` applies `coll::sorted`
    v} *)

type step = {
  functor_ : Symbol.Application.functor_;
  applies : Symbol.Application.functor_;  (** in its body *)
}

val between : Symbol.Application.functor_ list -> step list
(** [between functors] is a step from each of [functors] to the one after it. *)

val note : step -> Source.Diagnostic.note
(** [note step] says what the functor of [step] applies, as above. *)

val text : Symbol.Application.functor_ -> string
(** [text functor_] is its name with that of its file, `coll::sorted`. *)
