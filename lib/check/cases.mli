(** The labels of a `switch`. *)

type operand = {
  value : Typed.expr;
  qualifiers : Ty.qualifiers option;
      (** of the place that the value is in. [None] if it is in none. *)
}

type t = {
  case : Typed.case;
  span : Source.Span.t;
  binding : Ast.binding option;
  payload : Ty.slot;  (** what a case of an enum union holds, or [Void] *)
}

val read : State.t -> operand -> Ast.case_label -> t option
(** [None] when it has been reported. *)

val report_repeated : State.t -> t list -> unit
(** Report the labels that repeat an earlier one. *)

val is_default : t -> bool
val binds : t -> bool

val otherwise :
  State.t -> operand -> at:Source.Span.t -> t option list -> Typed.otherwise
(** What happens to a value that has no case, given every label. One of an enum
    or an enum union must have one, or it is reported. *)

type bound = { token : Token.t; ty : Ty.t; case : Typed.member; by : Typed.by }

val bound : State.t -> operand -> t list -> bound list
(** The variables that the labels of one body declare. Only a single label can,
    or it is reported, and then the type is [Error]. *)
