module Types = struct
  type entity_kind = Function | Variable | Type

  (** Whether a definition is still owed for what is declared. *)
  type completeness = Complete | Needs_definition

  type entity = {
    symbol : Symbol.t;
    kind : entity_kind;
    completeness : completeness;
  }

  (** What a name stands for. An [Unknown] one is declared, but by something
      that has been reported, so a use of it is not an error of its own. *)
  type 'a entry = Known of 'a | Unknown

  type 'a included =
    | Included of 'a
    | Not_found
    | Cycle of Symbol.Module_id.t list
        (** the modules of the cycle, in the order they include each other,
            starting and ending with the same one *)
end

module type S = sig
  include module type of struct
    include Types
  end

  type t
  (** A module as names see it: what it declares at its top level. It has no
      links to a syntax tree. *)

  val id : t -> Symbol.Module_id.t
  val find : string -> t -> entity entry option
  val find_module : string -> t -> t entry option

  val lookup : Ast.path -> t -> (entity option, Source.Diagnostic.t) result
  (** What a path stands for at the top level of the module, every name but the
      last being a module. [None] when that has been reported. *)

  val abstract_type_in_module : Source.Span.t -> Source.Diagnostic.t
  (** Of a `type N;` outside an interface. *)

  val next_index : t -> int
  (** The first index that no symbol of the module's top level has. *)

  type include_ := string -> t included
  (** The module that [#include "name"] denotes in the file being read. *)

  val of_interface :
    Symbol.Module_id.t ->
    include_:include_ ->
    Ast.file ->
    t * Source.Diagnostic.t list
  (** What a [.c6i] declares. *)

  val of_implementation :
    Symbol.Module_id.t ->
    interface:t option ->
    include_:include_ ->
    Ast.file ->
    t * Source.Diagnostic.t list
  (** What a [.c6] declares, together with its interface, checked to define what
      the interface leaves open. Function bodies are not read. *)
end
