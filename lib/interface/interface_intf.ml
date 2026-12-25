module Types = struct
  type linkage =
    | Native
    | C_symbol  (** declared [extern]: the symbol is the name itself *)

  type constant =
    | Integer_constant of { ty : Integer.t; value : Z.t }
    | Floating_constant of { ty : Floating.t; value : float }
    | Enumerator of { enum : Ty.enum; value : Z.t }

  type kind =
    | Function of Ty.signature
    | Variable of Ty.slot
    | Constant of constant

  type value = { kind : kind; linkage : linkage }

  type t = {
    values : value Symbol.Map.t;  (** the functions, variables and constants *)
    types : Ty.slot Symbol.Map.t;  (** what each named type stands for *)
    structs : Ty.structs;
    enums : Ty.enums;
  }
  (** What the names at a module's top level are, the members of the structs in
      them and the enumerators of the enums. *)
end

module type S = sig
  include module type of struct
    include Types
  end

  module Elaborate = Elaborate
  module Annotation = Annotation

  val empty : t

  val prelude : Target.t -> t
  (** The types that every module has without an include. *)

  val union : t -> t -> t
  (** Of different modules, or of a module and its own interface. *)

  val read :
    Target.t ->
    Modules.t ->
    Symbol.Body_id.origin ->
    declared:t ->
    included:t ->
    constant:Elaborate.constant ->
    Ast.file ->
    t * Source.Diagnostic.t list
  (** The types of what a file declares, and nothing of other modules.
      [declared] is what the module's interface has given, which the file must
      agree with; it is part of the result, with the types it leaves abstract
      defined. [included] is that of the modules the file includes. [constant]
      is as for [Elaborate.create]. *)

  val not_a_type : Source.Span.t -> Source.Diagnostic.t
  val defined_as_itself : Source.Span.t -> Source.Diagnostic.t
end
