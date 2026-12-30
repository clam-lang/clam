open Ast

type t = { file : Driver.file; name : Token.t; params : functor_param list }

let in_file functor_ (file : Driver.file) =
  let is_it ({ functor_id; _ } : Modules.functor_) =
    Symbol.Application.equal_functors functor_id functor_
  in
  let declared = function
    | Decl_module decl -> (
        match (Module_decl.name decl, Module_decl.params decl) with
        | Some name, Some params
          when Modules.written_functor decl file.names |> Option.exists is_it ->
            Some { file; name; params }
        | _ -> None)
    | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
    | Decl_attr _ | Decl_module_type _ | Decl_using _ | Decl_error _ ->
        None
  in
  if Symbol.Module_id.equal functor_.module_id (Modules.id file.names) then
    List.filter_map declared (File.decls file.tree)
  else []

let header { file; name; params } =
  let written ({ start; stop } : Source.Span.t) =
    String.sub file.text start (stop - start)
  in
  let params = List.filter_map span params |> List.map written in
  Format.asprintf "module %s(%s)" (written name.span)
    (String.concat ", " params)
