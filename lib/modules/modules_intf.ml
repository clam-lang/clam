module Types = struct
  type entity_kind = Function | Variable | Type | Constant

  (** Whether a definition is still owed for what is declared. *)
  type completeness = Complete | Needs_definition

  type entity = {
    symbol : Symbol.t;
    kind : entity_kind;
    completeness : completeness;
  }

  (** What a name stands for. An [Unknown] one is declared, but by something
      that has been reported, so a use of it is not an error of its own. *)
  type 'a entry =
    | Known of 'a
    | Unknown
    | Not_implemented of string
        (** declared by a C header with something that is not implemented, named
            as [Diagnostic.not_implemented] has it. Only a use of it is
            reported. *)

  type tag = { kind : Ast.tag_kind; entry : entity entry }
  (** A tag of a C header, such as `struct stat`. Tags have names of their own.
  *)

  (** Why a macro of a C header is not among what the header declares. *)
  type unusable_macro = Has_parameters | No_usable_expression

  (** What an [#include] names. *)
  type file =
    | Module of string
    | Headers of string list  (** of C, each with any brackets *)

  type 'a included =
    | Included of 'a
    | Not_found
    | Cycle of Symbol.Module_id.t list
        (** the modules of the cycle, in the order they include each other,
            starting and ending with the same one *)
    | Headers_failed of string list  (** what is wrong with them *)
end

module type S = sig
  include module type of struct
    include Types
  end

  type t
  (** A module as names see it: what it declares at its top level. It has no
      links to a syntax tree. *)

  type written =
    | Body of t  (** [{ ... }] *)
    | Refined of { base : t; result : t }
        (** [S<N = T>]. The result has its own symbol for each of what the base
            declares. *)

  val empty : Symbol.Module_id.t -> t
  (** One that declares nothing. *)

  val id : t -> Symbol.Module_id.t

  val header_files : t -> Path.t list
  (** The headers that a module of C's was made from, and none for any other. *)

  val find : string -> t -> entity entry option

  val entities : t -> entity list
  (** By name, without those that have been reported. *)

  val find_module : string -> t -> t entry option

  val find_module_type : string -> t -> t entry option
  (** A module type is what a module of it declares. *)

  val within : around:t -> t -> t
  (** The names in a module type, and those around it, as its declarations see
      them. *)

  val written_module_type : start:int -> t -> written option
  (** The module type written at this offset of the module's file, unless it is
      only a path or has been reported. *)

  val has_body : t -> Symbol.Body_id.t -> bool
  (** Whether the body is one of the module type's own. *)

  val instance_body : t -> Symbol.Body_id.t -> Symbol.Body_id.t
  (** What the body of the module type's [base] is in it. Only for the [result]
      of a [Refined]. *)

  val lookup : Ast.path -> t -> (entity option, Source.Diagnostic.t) result
  (** What a path stands for at the top level of the module, with the names that
      its file's [using]s bring in, every name but the last being a module.
      [None] when that has been reported. *)

  val modules_along : Ast.path -> t -> (Token.t * t) list
  (** The modules that the names of a path stand for, looked up as [lookup]
      does, up to one that is not found. The last name is not among them. *)

  val lookup_tag :
    Ast.ty_tag -> t -> (entity option, Source.Diagnostic.t) result
  (** The same, for [struct m::name]. *)

  val abstract_type_in_module : Source.Span.t -> Source.Diagnostic.t
  (** Of a `type N;` outside an interface. *)

  val next_index : t -> int
  (** The first index that no symbol of the module's top level has. *)

  val included_modules : Ast.decl -> string list
  (** The name in each [module m = #include "name";] in a declaration, when it
      is of a Clam module. *)

  val of_headers :
    files:Path.t list ->
    tags:(string * tag) list ->
    unusable_macros:(string * unusable_macro) list ->
    (string * entity entry) list ->
    t
  (** The declarations of C headers, which are these files. The last of a name
      counts. An unusable macro is only for the error when nothing else has its
      name. *)

  type include_ := file -> t included
  (** The module that [#include "name"] denotes in the file being read. *)

  val of_interface :
    Symbol.Module_id.t ->
    include_:include_ ->
    Ast.file ->
    t * Source.Diagnostic.t list
  (** What a [.clmi] declares. *)

  val of_implementation :
    Symbol.Module_id.t ->
    interface:t option ->
    include_:include_ ->
    Ast.file ->
    t * Source.Diagnostic.t list
  (** What a [.clm] declares, together with its interface, checked to define
      what the interface leaves open. Function bodies are not read. *)
end
