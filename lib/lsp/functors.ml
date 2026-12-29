open Ast

type t = { file : Driver.file; name : Token.t; params : functor_param list }

let declared_by file ({ start; _ } : Symbol.Application.functor_) = function
  | Decl_module decl -> (
      match (span decl, Module_decl.name decl, Module_decl.params decl) with
      | Some whole, Some name, Some params when whole.start = start ->
          Some { file; name; params }
      | _ -> None)
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_module_type _ | Decl_using _ | Decl_error _ ->
      None

let find files (functor_ : Symbol.Application.functor_) =
  let in_file (file : Driver.file) =
    if
      file.origin = Symbol.Body_id.Implementation
      && Symbol.Module_id.equal functor_.module_id (Modules.id file.names)
    then List.find_map (declared_by file functor_) (File.decls file.tree)
    else None
  in
  List.find_map in_file files

let header { file; name; params } =
  let written ({ start; stop } : Source.Span.t) =
    String.sub file.text start (stop - start)
  in
  let params = List.filter_map span params |> List.map written in
  Format.asprintf "module %s(%s)" (written name.span)
    (String.concat ", " params)
