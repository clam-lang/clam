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
    each long text. *)

type kind =
  | Of_clam of Core.adt_kind
  | Of_header of C_include.struct_
      (** The C uses the definition of the header, and has none of its own. *)

type tag = {
  kind : kind;
  name : string;
      (** `Pair` or `2_Pair`. For one of a header it is only a part of the names
          of arrays and slices. *)
}

val empty : t

val make :
  struct_of_header:(Symbol.Body_id.t -> C_include.struct_ option) ->
  enums:C_include.enum list ->
  headers:C_include.entity list ->
  macros:String.Set.t ->
  long_texts:Long_texts.t ->
  Aggregates.t list ->
  t
(** [make ~struct_of_header ~enums ~headers ~macros ~long_texts aggregates]
    gives a tag to each struct, union and enum union in [aggregates]. Arrays and
    slices have none, as their names are made from their elements.

    {v
    the first struct with a name          Pair
    another one with the name             2_Pair
    structs with no name                  1, 2, ...
    C's struct point                      struct_point
    a struct of C that only has a
    typedef name, Size                    typedef_Size_8d777f38
    one that has no name at all           unnamed_0cc175b9
    v}

    [struct_of_header] gives how C writes a struct if it is of a header, [enums]
    the enums that the C names too, [headers] all that it uses of headers, and
    [macros] the names of the macros without parameters. The hash of the last
    two is of the header and of that, so it is the same in every C file.

    `Lower` has counted them ({!Core.adt}), so the module itself and every
    module that includes it give them the same tags.

    [long_texts] is for {!long_text}. *)

val find : Symbol.Body_id.t -> t -> tag
(** [find id tags] is the tag of the struct [id]. It raises [Not_found] if it
    was not among the aggregates. *)

val long_text : Long_texts.text -> t -> string option
(** [long_text text tags] is {!Long_texts.name} for the long texts of the
    module. *)

val hidden_macros : t -> string list
(** [hidden_macros tags] is each macro that has the name of a struct or an enum
    of a header, or of a member of a struct. glibc has

    {v
    struct sigaction { union { __sighandler_t sa_handler; ... } __sigaction_handler; ... };
    #define sa_handler __sigaction_handler.sa_handler
    v}

    and to C, `s.__sigaction_handler.sa_handler` is then something else. *)

val arguments_as : string -> t -> string option list
(** [arguments_as name tags] is the type that the C casts each argument of the
    function [name] of a header to, if it needs one. The list is empty for a
    function that is declared without types such as `_Float32`
    ({!C_include.extended_float}). *)

val is_assignable : Core.ty -> t -> bool
(** [is_assignable ty tags] is whether C can assign to a variable of the type
    [ty]. It can't if a struct of a header in it has a `const` member. In a
    struct of Clam the C leaves that `const` out. *)

val has_volatile_member : Core.ty -> t -> bool
(** [has_volatile_member ty tags] is whether a struct in [ty] has a `volatile`
    member, as `struct device { volatile int regs[2]; };`. C can assign it, but
    must not copy its bytes: what is `volatile` is only read and written as
    that. *)
