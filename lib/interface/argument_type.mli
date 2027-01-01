(** Whether a type can be given for an abstract type of a functor's parameter.

    {v
    module type Ord {
        type Key;
        int compare(Key a, Key b);
    }
    module sort(elem : Ord) {
        void swap(elem::Key* a, elem::Key* b) {
            elem::Key old = *a;
            *a = *b;
            *b = old;
        }
    }
    v}

    The body is checked once, where nothing is known of `Key`. It can hold one
    by value, and assign to one. So this asks of each argument that both can be
    done:

    {v
    type Key = int;                            fine
    type Key = const char*;                    fine, the pointer is not const
    type Key = struct { const int id; };       cannot be assigned
    type Key = lib::Hidden;                    its size is not known
    type Key = void;                           it has no values
    type Key = own::wide;                      no array of it, if `wide` is an int
                                               that a C header aligns to 16
    v} *)

val has_size :
  incomplete:(Ty.t -> (Source.Span.t -> Source.Diagnostic.t) option) ->
  Ty.t ->
  bool
(** [has_size ~incomplete ty] is whether the body can hold a [ty] by value. The
    structs that the functor makes must not get one that it cannot hold, as they
    would have no size either. *)

val check :
  Ty.structs ->
  is_assignable:(Ty.slot -> bool) ->
  incomplete:(Ty.t -> (Source.Span.t -> Source.Diagnostic.t) option) ->
  at:Source.Span.t ->
  name:string ->
  Ty.slot ->
  Source.Diagnostic.t option
(** [check structs ~is_assignable ~incomplete ~at ~name slot] is the error at
    [at], where the argument is written, if its type [name] cannot be [slot].
    [incomplete] is [Elaborate.incomplete], which tells whether the size of a
    type is known, and [is_assignable] is [Value_facts.is_assignable]. [structs]
    has the members of the structs in [slot], for the size of an element. It is
    [None] for a type that has been reported. *)
