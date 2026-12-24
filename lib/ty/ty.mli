(** Types. *)

type t =
  | Int
  | Bool
  | Void
  | Error  (** of something that has been reported; it agrees with any type *)

type signature = { params : t list; result : t }

val agrees : t -> t -> bool

val reconcile : t -> t -> t
(** What two types that should be one stand for: [Error] when they differ. *)

val has_unknown_params : signature -> bool
(** Whether the type of a parameter was reported, as in `f(void)`. The number of
    parameters says nothing then. *)

val signatures_agree : signature -> signature -> bool
val pp : Format.formatter -> t -> unit

val pp_signature : Format.formatter -> signature -> unit
(** As the language writes a function type: [int(int, bool)]. *)
