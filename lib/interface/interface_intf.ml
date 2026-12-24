module Types = struct
  type linkage =
    | Native
    | C_symbol  (** declared [extern]: the symbol is the name itself *)

  type kind = Function of Ty.signature | Variable of Ty.t
  type value = { kind : kind; linkage : linkage }

  type t = value Symbol.Map.t
  (** What each function and variable at a module's top level is. *)
end

module type S = sig
  include module type of struct
    include Types
  end

  module Type_syntax = Type_syntax
  module Annotation = Annotation

  val empty : t

  val union : t -> t -> t
  (** Of different modules, or of a module and its own interface. *)

  val read : Modules.t -> declared:t -> Ast.file -> t * Source.Diagnostic.t list
  (** The types of what a file declares. [declared] is what the module's
      interface has given, which the file must agree with; it is part of the
      result. *)
end
