(** Puts what each name really is in the Core of a module or of the body of a
    functor, and leaves out what is not needed then.

    Of `shape`, from which both `s` and `t` are made, and a `puts` that is one
    of a C header, this is kept:

    {v
    import s::sum               shape::sum       kept
    import t::sum               shape::sum       there already
    import shape::sum           shape::sum       there already
    import s::puts              header::puts     the header declares it
    v} *)

type names = {
  mapper : Core_map.mapper;
  global : Symbol.t -> Lookup.global;
      (** what a function or a variable is, as in [mapper], with its header *)
  structs : Aggregates.definitions;
      (** the structs by their ids after [mapper], with what [mapper] puts in
          them *)
  definition : Symbol.t -> Symbol.t;
      (** the name for a function or a variable that the Core defines *)
}

val make : names -> Core.t -> Core.t
(** [make names core] is [core] with [names] in it. Its [adts] are the structs
    that it uses then, also those that [core] did not have. One that another
    module hides is only [declared] if nothing here needs its size, so no more
    is read for it. A function or a variable is imported once for each type that
    it is used with. *)

val once : Core.import list -> Core.import list
(** [once imports] is [imports] with one import for each function or variable
    and type, and none for one of a C header.

    A function can be there with two types, as it can stand for members of two
    module types, of which one has a `restrict` that it leaves out:

    {v
    module type Strict { int f(int* restrict p); }
    module type Plain { int f(int* p); }

    module a : Strict = impl;           import int impl::f(int* restrict);
    module b : Plain = impl;            import int impl::f(int* );
    v}

    The C compiler then sees both, and that they are compatible. An `extern` one
    can also have two types if one of them has an abstract type in it. Two
    modules that declare the same `extern` function give that without [Mono]
    too, and the C backend names them. *)
