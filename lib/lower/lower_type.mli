(** The types and members of [Ty] as Core has them.

    Core has fewer types, as some differences only matter to the checks that are
    done by now:

    {v
    in Clam                          in Core
    -------------------------------  ---------------
    type Color = enum { red };       int
    int*  and  int*?                 int*
    the type of nullptr              void*
    struct, union, enum union        Adt, by its id
    v} *)

val ty : Ty.t -> Core.ty
(** [ty t] is [t] in Core. It raises on [Error], which is only in a module that
    has errors, and on a function type that is not behind a pointer, as no value
    has one. *)

val slot : Ty.slot -> Core.slot
(** [slot held] is what a variable, a member or an element holds, with its
    `const` and `volatile`. *)

val signature : Ty.signature -> Core.signature

val integer_type : Ty.t -> Integer.t
(** [integer_type t] is the integer type [t], or the one that the enum [t] is
    made of. It raises for any other type. *)

val floating_type : Ty.t -> Floating.t
(** [floating_type t] is the floating type [t]. It raises for any other type. *)

val member : Typed.member -> Core.member
