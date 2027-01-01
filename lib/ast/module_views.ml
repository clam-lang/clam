module Node = Cst.Node
open Ast_intf.Types
open Cast
open Children

module Module_body = struct
  let decls n = child_views decl n
end

module Functor_param = struct
  let name = ident
  let module_type n = first_child_view module_type n
end

module Module_ascription = struct
  let module_type n = first_child_view module_type n
end

module Module_decl = struct
  let attributes = attributes
  let name = ident

  let params n =
    child Cst.FunctorParams n |> Option.map (children Cst.FunctorParam)

  let parameters_span n = child Cst.FunctorParams n |> Option.and_then span
  let ascription n = child Cst.ModuleAscription n
  let body n = child Cst.ModuleBody n
  let bound n = n |> after Token.Eq |> first module_expr

  (* Whether the `;` comes right after the name, the parameters and the module
     type. It does not in `module f(p : S) : T R { ... }`, where the parser has
     reported `R`. *)
  let ends_after_header n =
    Option.is_some (child_token (fun k -> k = Token.Semi) n)
    && Option.is_none (first_child_view module_expr n)

  let form n =
    match (params n, body n, bound n, ascription n) with
    | None, Some body, _, _ -> Some (Module_with_body body)
    | Some params, Some body, _, _ -> Some (Functor_with_body { params; body })
    | (Some _ | None), None, Some e, _ -> Some (Module_bound e)
    | Some params, None, None, _ when ends_after_header n ->
        Some (Functor_declared params)
    | None, None, None, Some _ when ends_after_header n -> Some Module_declared
    | (Some _ | None), None, None, _ -> None
end

module Module_type_decl = struct
  let attributes = attributes
  let name = ident
  let module_type n = first_child_view module_type n
end

module Using_decl = struct
  let attributes = attributes
  let names n = child_tokens is_ident n

  let form n =
    let is_module =
      Option.is_some (child_token (fun k -> k = Token.Module) n)
    in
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
  let bindings n = within Cst.TypeBindings (children Cst.TypeBinding) n
end

module Mt_body = struct
  let decls n = child_views decl n
end

module Me_path = struct
  let path n = child Cst.Path n
end

module Me_apply = struct
  let functor_ n = child Cst.Path n
  let args n = within Cst.ModuleArgs (children Cst.Path) n
end

module Module_case = struct
  let case = case
  let module_ n = n |> after Token.Colon |> first module_expr
end

module Me_switch = struct
  let condition n = first_child_view expr n
  let cases = children Cst.ModuleCase
end
