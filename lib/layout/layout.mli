(** How much room C gives a value. *)

type t = {
  size : Z.t;
      (** in bytes. A bit-field is counted as a whole one of its type, so that a
          struct with some can be smaller. *)
  alignment : int;
}

val limit : Z.t
(** A type of this size or more is not accepted by every C compiler. *)

val is_too_large : t -> bool

val of_type : Ty.structs -> Ty.t -> t
(** Each struct is laid out once for all the uses of [of_type structs]. Raises
    for a type that has no size. *)
