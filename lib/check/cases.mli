(** Checks the labels of a `switch`, and finds what they leave out.

    {v
    type Shape = enum union { float circle; float square; void none; };

    float grow(Shape s) {
        switch (s) {
            case .circle(r):
                return 3.0f * r * r;
            case .square( *side ):
                *side += 1.0f;
                return *side * *side;
            case .none:
                return 0.0f;
        }
    }
    v}

    Each label becomes a [Typed.case], and can bind a variable:

    {v
    label                      case            bound
    case .circle(r):           Case circle     r, a float: a copy
    case .square( *side ):     Case square     side, a float* into s
    case .none:                Case none       nothing
    v}

    Every case of `Shape` has a label, so there is no way past the `switch` and
    the function needs no `return` after it. Without `case .none:` it would be
    this error:

    {v error: non-exhaustive `switch`: `none` not covered v}

    A `switch` on an integer need not have a label for every value. *)

type operand = {
  value : Typed.expr;
  access : Ty.access option;
      (** of the place that the value is in, or [None] if it is in none, as what
          a call returns *)
}
(** What the `switch` is on. *)

type t = {
  case : Typed.case;
  span : Source.Span.t;
  binding : Ast.binding option;  (** the `(r)` of `case .circle(r):` *)
  payload : Ty.slot;  (** what a case of an enum union holds, or [Void] *)
}
(** A label that was read. *)

val read : State.t -> operand -> Ast.case_label -> t option
(** [read st operand label] is [label] in a `switch` on [operand]. It is [None]
    when it has been reported: the value is not a constant or has another type,
    or the enum union has no such case. *)

val report_repeated : State.t -> t list -> unit
(** [report_repeated st labels] reports each of [labels] that is for the same
    value as an earlier one, and a second `default`. *)

val is_default : t -> bool
(** [is_default label] is whether [label] is `default:`. *)

val binds : t -> bool
(** [binds label] is whether [label] declares a variable, as `case .circle(r):`
    does. *)

val otherwise :
  State.t -> operand -> at:Source.Span.t -> t option list -> Typed.otherwise
(** [otherwise st operand ~at labels] is what happens to a value that none of
    [labels] is for. [labels] is all of the `switch`, as [read] gave them, and
    [at] is the operand, for the message.

    {v
    switch on                     with default    without
    an integer or a bool          Nothing         Nothing: control goes past it
    an enum or an enum union      Nothing         Impossible: all are covered
    v}

    A value of an enum or an enum union with no label is reported. That is left
    out if a label is [None], as it may have been for that value. *)

type bound = { token : Token.t; ty : Ty.t; case : Typed.member; by : Typed.by }
(** A variable that a label declares: its name, its type, and the case whose
    value it is a copy of or a pointer to. *)

val bound : State.t -> operand -> t list -> bound list
(** [bound st operand labels] is the variables that [labels] declare, which
    share one body. Only a label that is alone can declare one: with several,
    the variable would have no value when another label is taken. Otherwise it
    is reported, and the type is [Error], so that its uses are not. *)
