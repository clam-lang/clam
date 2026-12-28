(** The constants of Core. *)

val nothing : Core.constant
(** The only value of `void`. *)

val size : int -> Core.constant
val index : int -> Core.index

val integer : Ty.t -> Z.t -> Core.constant
(** Of an integer type or an enum. *)

val floating : Ty.t -> Floating.value -> Core.constant

val zero : Core.ty -> Core.constant
(** Of a number or a pointer. *)

val one : Ty.t -> Core.constant

val case_value : Typed.constant -> Core.constant
(** What a `case` of a `switch` is compared with. *)

val static : State.t -> Core.ty -> Typed.constant -> Core.static
(** The value of a module's variable of the type. The array of a slice in it
    becomes a variable of its own. *)
