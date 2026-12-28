(** Makes the statements of Core. A ['a t] is a value and the statements that
    have to happen before it is used. *)

type 'a t

val pure : 'a -> 'a t
val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t
val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t

val all : 'a t list -> 'a list t
(** One after another. Nothing is held, unlike in {!in_order}. *)

val value : 'a t -> 'a
(** The value alone, to look at it: its statements are still needed. *)

val stmts : unit t -> Core.stmt list

(** {1 Names} *)

type counter
(** Gives the locals and labels of a module an index each. *)

val counter : unit -> counter

type supply
(** What a statement is made with: a counter, and the part of the source that it
    is for. *)

val supply : counter -> Source.Span.t -> supply

val within : supply -> Source.Span.t -> supply
(** For a smaller part of the source. *)

val span : supply -> Source.Span.t
val fresh : supply -> int
val variable : supply -> string option -> Core.slot -> Core.local

val temporary : supply -> Core.ty -> Core.local
(** It must get its value once, before it is read. *)

val label : supply -> Core.label

(** {1 Places} *)

val place_of_local : Core.local -> Core.place
val project : Core.place -> Core.projection list -> Core.place

(** {1 Slices} *)

val slice_pointer : Core.place -> Core.place
val slice_length : Core.place -> Core.place

val slice :
  element:Core.slot -> pointer:'part -> length:'part -> 'part Core.aggregate

(** {1 Statements} *)

val stmt : supply -> Core.stmt_kind -> Core.stmt
val emit : supply -> Core.stmt_kind -> unit t
val of_stmts : Core.stmt list -> unit t

val if_ : supply -> Core.operand -> then_:unit t -> else_:unit t -> unit t
(** A variable that a side declares without a value is declared in front
    instead, so that the array of a slice literal lasts as long as the block it
    is written in. *)

val hoisted : Core.stmt list -> Core.stmt list * Core.stmt list
(** The declarations of variables without a value, and the rest. *)

(** {1 Values}

    Each of these puts a value in a temporary only if it has to. *)

val declare : supply -> Core.rvalue -> Core.local t
(** A temporary, always. *)

val operand : supply -> Core.rvalue -> Core.operand t

val place : supply -> Core.operand -> Core.place t
(** Where the value is. *)

val index : supply -> Core.operand -> Core.index t

(** {1 Order}

    A [Load] reads its place where it is used, not where it was made. If
    something is written in between, the value must be held first. *)

val hold : supply -> Core.operand -> Core.operand t
(** The value it has now, whatever is written later. *)

val hold_place : supply -> Core.place -> Core.place t
(** The place that it is now: later writes can change what is in it, but not
    which one it is. *)

val before : later:'b t -> ('a -> 'a t) -> 'a t -> 'a t
(** [before ~later hold value] holds the value if [later], which comes after it,
    writes anything. *)

val both : hold:('a -> 'a t) -> 'a t -> 'b t -> ('a * 'b) t
(** One and then the other. The first is held if the second writes anything. *)

val in_order : supply -> Core.operand t list -> Core.operand list t
(** The operands of one operation, evaluated from left to right. *)
