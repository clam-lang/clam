(** The error for a functor that is applied in its own body, by itself or
    through others. Each application is compiled for its own arguments, so
    making such a functor would most often never end.

    The body of a functor inside it is a part of its body. An application there
    can come to an end, as making `tree` makes nothing for `map_to`. It is
    rejected all the same, as in OCaml, where `tree` is not in scope there:

    {v
    module tree(elem : Ord) {
        module map_to(other : Ord) {
            module target = tree(other);
        }
    }
    v} *)

val by_itself : name:string -> Source.Span.t -> Source.Diagnostic.t
(** [by_itself ~name span] is for the functor [name], which its own body applies
    at [span].

    {v
    module nest(elem : Ord) {
        module inner = nest(elem);
    }

    error: functor `nest` is applied in its own body
    v} *)

val by_functor_inside :
  name:string -> inside:string -> Source.Span.t -> Source.Diagnostic.t
(** [by_functor_inside ~name ~inside span] is for the functor [name], which the
    body of the functor [inside] applies at [span], where [inside] is written in
    the body of [name]. For the `tree` above, with `map_to` for [inside]:

    {v
    error: functor `tree` is applied in its own body
      = help: declare a functor outside `tree` that takes the arguments of both
    v} *)

val through_others :
  Symbol.Application.step list ->
  applied_by:Symbol.Application.user option ->
  Source.Span.t ->
  Source.Diagnostic.t
(** [through_others circle ~applied_by span] is for the functor that the first
    step of [circle] starts from, where each step starts from what the one
    before it applies, and the last one applies the first functor. [span] is the
    application in the file that leads there, and [applied_by] is the functor
    that this one is a part of, if it is in one.

    {v
    // one.clm
    module two = #include "two";
    module f(elem : Any) { module inside = two::g(elem); }
    // two.clm
    module one = #include "one";
    module g(elem : Any) { module inside = one::f(elem); }

    error: functor `f` is applied in its own body
        module f(elem : Any) { module inside = two::g(elem); }
                                               ^^^^^^^^^^^^ this leads back to `one::f`
      = note: `two::g` applies `one::f`
    v}

    If `one.clmi` and `two.clmi` declare the two, and each `.clm` defines its
    own as the other one, there is no body:

    {v
    error: functor `f` is defined as itself
        module f = two::g;
                   ^^^^^^ this leads back to `one::f`
      = note: `two::g` is defined as `one::f`
    v} *)
