type t
(** What the names in a file stand for. *)

val empty : t
(** For a file with no names in it. *)

val run : Modules.t -> Ast.file -> t * Source.Diagnostic.t list
(** Resolve the bodies and initializers of a module's [.clm]. The module is its
    own, as {!Modules.of_implementation} gives it. Members, methods and the
    names of cases need types and are left to the checker. *)

val in_expression : Symbol.t list -> Ast.expr -> t * Source.Diagnostic.t list
(** Resolve an expression that is in no function, where only these symbols have
    names. *)

val definition : Token.t -> t -> Symbol.t option
(** The symbol of a variable, parameter or enumerator declared in a function, by
    the token that names it. *)

val use : Ast.path -> t -> Symbol.t option
(** What a path in an expression stands for. [None] when that has been reported.
*)

val definition_start : Symbol.t -> t -> int option
(** Where the name is that declares a symbol in a function. *)

val use_at : int -> t -> Symbol.t option
(** What the path that starts at an offset stands for, as [use]. *)

val next_index : t -> int
(** The first index that no symbol of the module has, at its top level or in a
    function. *)

val pp : Format.formatter -> t -> unit
(** Every definition and use, by position, for tests. *)
