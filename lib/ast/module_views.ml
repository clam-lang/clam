module Node = Cst.Node
open Ast_intf.Types
open Cast
open Children

module Module_body = struct
  let decls n = all_kids decl n
end

module Functor_param = struct
  let name = ident
  let module_type n = first_kid module_type n
end

module Module_ascription = struct
  let module_type n = first_kid module_type n
end

module Module_decl = struct
  let attributes = attributes
  let name = ident

  let params n =
    child Cst.FunctorParams n |> Option.map (children Cst.FunctorParam)

  let ascription n = child Cst.ModuleAscription n
  let body n = child Cst.ModuleBody n
  let bound n = n |> after [ Token.Eq ] |> first module_expr

  let form n =
    match (params n, body n, bound n) with
    | None, Some body, _ -> Some (Module_with_body body)
    | Some params, Some body, _ -> Some (Functor_with_body { params; body })
    | (Some _ | None), None, Some e -> Some (Module_bound e)
    | Some params, None, None -> Some (Functor_declared params)
    | None, None, None -> None
end

module Module_type_decl = struct
  let attributes = attributes
  let name = ident
  let module_type n = first_kid module_type n
end

module Using_decl = struct
  let attributes = attributes
  let names n = kid_tokens is_ident n

  let form n =
    let is_module = Option.is_some (kid_token (fun k -> k = Token.Module) n) in
    match (child Cst.Path n, is_module, child Cst.UsingNames n) with
    | None, _, _ -> None
    | Some path, true, _ -> Some (Using_module path)
    | Some path, false, Some list ->
        Some (Using_names { path; names = names list })
    | Some path, false, None -> Some (Using_name path)
end

module Mt_path = struct
  let path n = child Cst.Path n
end

module Type_binding = struct
  let name = ident
  let ty n = child Cst.Type n
end

module Mt_with = struct
  let path n = child Cst.Path n

  let bindings n =
    child Cst.TypeBindings n
    |> Option.fold ~none:[] ~some:(children Cst.TypeBinding)
end

module Mt_body = struct
  let decls n = all_kids decl n
end

module Me_path = struct
  let path n = child Cst.Path n
end

module Me_apply = struct
  let functor_ n = child Cst.Path n

  let args n =
    child Cst.ModuleArgs n |> Option.fold ~none:[] ~some:(children Cst.Path)
end

module Module_case = struct
  let case = case
  let module_ n = n |> after [ Token.Colon ] |> first module_expr
end

module Me_switch = struct
  let condition n = first_kid expr n
  let cases = children Cst.ModuleCase
end
