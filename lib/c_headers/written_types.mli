(** Finds how C can write the type of a struct or an enum of a header, also of
    one that has no name. The declaration that such a type is in leads to it, so
    `typeof` can:

    {v
    struct shape { struct { int x; } corner; };
    typedef struct { int w; } Size;
    typedef struct { int h; }* Handle;

    shape            struct shape
    of corner        typeof_unqual((( *(struct shape* )0)).corner)
    of Size          Size
    behind Handle    typeof_unqual(( *( *(Handle* )0)))
    v}

    It is `typeof_unqual`, as the declaration can have a `const` that the type
    has not. *)

type t
(** What was found so far for the headers of one import. It changes as more is
    asked for: the declarations around a type with no name are gone through
    once, however many such types are among them. *)

val create : unit -> t
(** [create ()] is empty. It must not be used after the units whose cursors it
    was given, as for {!Clang.Table}. *)

val find : t -> 'unit Clang.cursor -> string option
(** [find t definition] is how C can write the struct, the union or the enum at
    [definition] once its header is included. It is [None] for an anonymous
    member, as [struct { int x; };] in another struct, whose type C has no way
    to write. *)

val own_name : 'unit Clang.cursor -> string option
(** [own_name cursor] is the name alone: `struct shape`, or the `Size` that a
    typedef gives to one with no tag. It is [None] for that of `corner` and that
    behind `Handle`. *)
