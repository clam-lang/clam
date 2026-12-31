open Ast

type t = { file : Driver.file; name : Token.t; params : functor_param list }

let written_in (file : Driver.file) =
  Modules.written_functors (File.decls file.tree) file.names
  |> List.filter_map (fun ({ functor_id; syntax; _ } : Modules.functor_) ->
      match (Module_decl.name syntax, Module_decl.params syntax) with
      | Some name, Some params -> Some (functor_id, { file; name; params })
      | _ -> None)

let in_files files =
  let add index (functor_id, written) =
    let known =
      Symbol.Application.Functor_map.find_opt functor_id index
      |> Option.value ~default:[]
    in
    Symbol.Application.Functor_map.add functor_id (written :: known) index
  in
  List.concat_map written_in files
  |> List.fold_left add Symbol.Application.Functor_map.empty
  |> Symbol.Application.Functor_map.map List.rev

let header { file; name; params } =
  let written ({ start; stop } : Source.Span.t) =
    String.sub file.text start (stop - start)
  in
  let params = List.filter_map span params |> List.map written in
  Format.asprintf "module %s(%s)" (written name.span)
    (String.concat ", " params)
