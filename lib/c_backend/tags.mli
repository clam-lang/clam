(** What tells the structs of a module apart in C: the end of each one's tag,
    the name after `struct`.

    Two functions of a module can each have a `Pair`, but the structs of a C
    file all need different tags:

    {v
    int first() {
        type Pair = struct { int a; int b; };
        Pair p = { 1, 2 };
        return p.a;
    }
    long second() {
        type Pair = struct { long a; long b; };
        Pair p = { 1, 2 };
        return p.a;
    }
    v}

    The C has

    {v
    struct clam_tags_69ad500a_Pair { int clam_0; int clam_1; };
    struct clam_tags_69ad500a_2_Pair { long clam_0; long clam_1; };
    v}

    `clam_tags_69ad500a_` is from the module, `tags.clm`, and only `Pair` and
    `2_Pair` are from here. As no name in Clam starts with a digit, `2_Pair` is
    never the name of another struct.

    The number is made from the names and the order of the structs and not from
    where they are. So a change to anything else in an interface, as a comment,
    leaves the C of the modules that include it as it was. *)

type t
(** The tag of each struct of a module and of what it includes, and the name of
    each C symbol that it uses. *)

type kind = Struct | Union | Enum_union

type tag = {
  kind : kind;
      (** What C only declares is a [Struct], as it is not known to be a union.
      *)
  name : string;  (** `Pair` or `2_Pair` *)
}

val empty : t

val make : Aggregates.t list -> imports:Core.import list -> t
(** [make aggregates ~imports] gives a tag to each struct, union and enum union
    in [aggregates]. Arrays and slices have none, as their names are made from
    their elements.

    {v
    the first struct with a name          Pair
    another one with the name             2_Pair
    structs with no name                  1, 2, ...
    C's struct point                      struct_point
    a struct of C that only has a
    typedef name, Size                    typedef_Size
    v}

    `Lower` has counted them ({!Core.adt}), so the module itself and every
    module that includes it give them the same tags.

    [imports] is for {!extern_name}. *)

val find : Symbol.Body_id.t -> t -> tag
(** [find id tags] is the tag of the struct [id]. It raises [Not_found] if it
    was not among the aggregates. *)

val extern_name : string -> Core.import -> t -> string
(** [extern_name symbol import tags] is what tells the C symbol [symbol] apart
    when it is declared with the type that it has in [import].

    Two modules can declare one symbol with types that are the same in the whole
    program, and that the module which includes both can't know to be. With an
    abstract `Handle`, C sees two types, which it does not accept for one name:

    {v
    void close(lib::Handle* handle);      close
    void close(int* handle);              2_close
    v}

    So each type has a name, and both are linked to `close`. It raises if
    [import] is not among the imports that [tags] was made with. *)
