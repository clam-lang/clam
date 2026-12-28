module Types = struct
  type linkage =
    | Native
    | C_symbol  (** declared [extern]: the symbol is the name itself *)
    | C_header of C_include.entity

  type constant =
    | Integer_constant of { ty : Integer.t; value : Z.t }
    | Floating_constant of { ty : Floating.t; value : Floating.value }
    | Enumerator of { enum : Ty.enum; value : Z.t }
    | C_string of { element : Integer.t; units : int list }
        (** as [c"..."], with no zero at the end *)
    | Null

  (** What evaluating a C expression gives. *)
  type gives = Place | Value

  type kind =
    | Function of Ty.signature
    | Variable of Ty.slot
    | Constant of constant
    | Expression of { slot : Ty.slot; gives : gives }
        (** of C's, evaluated at each use, as by a function that returns the
            value or a pointer to the place *)

  type value = { kind : kind; linkage : linkage }

  type realized = {
    type_of : Ty.slot Symbol.Map.t;
    symbol_of : Symbol.t Symbol.Map.t;  (** of functions and variables *)
    body_of : Symbol.Body_id.t Symbol.Body_id.Map.t;
  }
  (** What the names and bodies of the modules that are given a module type, as
      by [module m : S = a;], are in the modules that they are made from. Those
      can be such modules too. *)

  type t = {
    values : value Symbol.Map.t;  (** the functions, variables and constants *)
    types : Ty.slot Symbol.Map.t;  (** what each named type stands for *)
    structs : Ty.structs;
    enums : Ty.enums;
    realized : realized;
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

  val c_string : Integer.t -> Ty.t
  (** The type of [c"..."], for this type of `char`. *)

  val evaluating : Ty.slot -> gives -> Ty.signature
  (** Of the function that an [Expression] is evaluated by. *)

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
