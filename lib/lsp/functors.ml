open Ast

type t = { file : Driver.file; name : Token.t; params : functor_param list }

let in_file functor_ (file : Driver.file) =
  let declared ({ functor_id; syntax; _ } : Modules.functor_) =
    match (Module_decl.name syntax, Module_decl.params syntax) with
    | Some name, Some params
      when Symbol.Application.equal_functors functor_id functor_ ->
        Some { file; name; params }
    | _ -> None
  in
  if Symbol.Module_id.equal functor_.module_id (Modules.id file.names) then
    Modules.written_functors (File.decls file.tree) file.names
    |> List.filter_map declared
  else []

let header { file; name; params } =
  let written ({ start; stop } : Source.Span.t) =
    String.sub file.text start (stop - start)
  in
  let params = List.filter_map span params |> List.map written in
  Format.asprintf "module %s(%s)" (written name.span)
    (String.concat ", " params)
