module Node = Cst.Node
open Cast
open Children

module File = struct
  let decls n = child_views decl n
end

module Attr_spec = struct
  let attrs = children Cst.Attr
end

module Attr = struct
  let words n = child_tokens (fun k -> k <> Token.ColonColon) n

  let prefixed n =
    Option.is_some (child_token (fun k -> k = Token.ColonColon) n)

  let prefix n =
    match (prefixed n, words n) with
    | true, prefix :: _ -> Some prefix
    | true, [] | false, _ -> None

  let name n =
    match (prefixed n, words n) with
    | true, [ _; name ] | false, [ name ] -> Some name
    | (true | false), _ -> None

  let arguments n =
    child Cst.AttrArgs n
    |> Option.map @@ fun args ->
       let rec inner = function
         | [] | [ _ ] -> []
         | t :: rest -> t :: inner rest
       in
       match Cst.Tokens.of_tree (syntax args).green with
       | [] -> []
       | _ :: rest -> inner rest
end

module Attr_decl = struct
  let attributes = attributes
end

module Alignas = struct
  let operand n = first_child_view operand n
end

module Type_param = struct
  let name = ident
end

module Type_def = struct
  let attributes = attributes
  let name = ident
  let type_params = type_params
  let ty n = child Cst.Type n
end

let is_extern n = Option.is_some (child_token (fun k -> k = Token.Extern) n)

let is_constexpr n =
  Option.is_some (child_token (fun k -> k = Token.Constexpr) n)

module Variable = struct
  let name = ident
  let initializer_ n = n |> after Token.Eq |> first expr
end

module Var_decl = struct
  let attributes = attributes
  let storage_specifiers n = child_tokens is_storage_specifier n
  let is_extern = is_extern
  let is_constexpr = is_constexpr
  let alignas = children Cst.Alignas
  let qualifiers n = child_tokens is_qualifier n
  let ty n = child Cst.Type n
  let variables = children Cst.Variable
end

module Param = struct
  let attributes = attributes
  let ty n = child Cst.Type n
  let name = ident
end

module Fn_decl = struct
  let attributes = attributes
  let storage_specifiers n = child_tokens is_storage_specifier n
  let is_extern = is_extern
  let is_constexpr = is_constexpr
  let alignas = children Cst.Alignas
  let result n = child Cst.Type n
  let name = ident
  let type_params = type_params
  let params n = within Cst.ParamList (children Cst.Param) n
  let variadic n = child Cst.ParamList n |> Option.and_then variadic
  let body n = child Cst.Block n
end

module Static_assert = struct
  let condition n = first_child_view expr n
  let message n = child_token (function Token.String _ -> true | _ -> false) n
end

module Macro_decl = struct
  let attributes = attributes
  let invocation n = child Cst.EMacro n
end
