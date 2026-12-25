(** Looking ahead over the tokens without reading them: where a type ends, and
    whether a statement begins as a declaration. A scan appends no event,
    reports nothing and burns no fuel, so the parser then reads each statement
    and each operand once. [docs/internals/parser.md] explains what it checks.
*)

(** How much of a type's text could also be read as an expression. *)
type shape =
  | Type_only  (** [T*], [const T], [Vec<int>], [unsigned]: only a type *)
  | Name_like  (** a path, then [[e]] any number of times *)
  | Call_like
      (** a path with [(a, b)] somewhere after it: a function type, or a call *)

type scanned = { stop : int; shape : shape }
(** A type that ends before the token at [stop]. *)

val type_ : Machinery.state -> int -> scanned option
(** The type that starts at a position: the longest text there that the grammar
    of types accepts. [None] when there is none. What is between square
    brackets, in a [struct], [union] or [enum] body and in the parentheses of
    [typeof] is skipped to the closing bracket and not checked. *)

val type_before :
  Machinery.state -> int -> stop:(Token.kind -> bool) -> scanned option
(** [type_], when a token that [stop] holds for follows the type. *)

val begins_declaration : Machinery.state -> int -> bool
(** Whether a statement that starts with a name at a position is a declaration:
    it begins with a type, then a name, then [=], [;] or [,]. Two beginnings
    that no expression has are taken for declarations too, to be reported as
    what they are: C's array declarator after two names in a row, [T xs[3]], and
    a function definition, [T f(U x) {]. *)

type auto = Auto_seen | No_auto

val infers_type : Machinery.state -> int -> auto:auto -> bool
(** Whether a declaration whose first specifiers end at a position has `auto`
    for its type: what is left is qualifiers on either side of an `auto`, or
    after the one that [auto] says was among those specifiers, and then a name
    with [=], [;] or [,] after it. *)

val attributes : Machinery.state -> int -> int option
(** Where the attribute specifiers that start at a position end, going by their
    brackets. The position itself when none starts there, and [None] when one is
    not closed. *)
