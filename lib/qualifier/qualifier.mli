(** What C's qualifiers say. *)

type constness = Mutable | Const

type volatility =
  | Stable
  | Volatile  (** each read and write happens, once and in order *)

type access = { constness : constness; volatility : volatility }
(** What can be done with something: with a variable or a member itself, or with
    what a pointer points to when it is reached through that pointer. *)

type aliasing =
  | May_alias
  | Restrict
      (** of a pointer: what it points to is reached only through it, as C has
          it *)

type qualifiers = { access : access; aliasing : aliasing }
(** What is written at one place in a type. In [int* const restrict p], the
    `const` is about [p] and the `restrict` about its pointer. *)

val full_access : access
val read_only : access
val unqualified : qualifiers

val both_access : access -> access -> access
(** Only what both allow. *)

val both : qualifiers -> qualifiers -> qualifiers
(** Those of either. *)

val qualifiers_text : qualifiers -> string option
(** As they are written, if there are any. *)
