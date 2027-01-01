module Node = Cst.Node
open Ast_intf.Types
open Cast
open Children

module Expr_lit = struct
  let tokens n = child_tokens (fun _ -> true) n
end

module Expr_path = struct
  let path n = child Cst.Path n
  let type_args n = Option.map type_args (child Cst.TypeArgs n)
end

module Expr_paren = struct
  let inner n = first_child_view expr n

  let as_type_or_expr n =
    let named p =
      match (Expr_path.path p, Expr_path.type_args p) with
      | Some path, None ->
          let path : Cst.child = Tree (syntax path).green in
          Some (view (Node.root { Cst.kind = TypeOrExpr; children = [ path ] }))
      | _, Some _ | None, _ -> None
    in
    match inner n with Some (Expr_path p) -> named p | _ -> None
end

let operator n =
  syntax n |> Node.child_tokens
  |> List.map (fun (t : Node.token) -> t.token.kind)

let binary_op : Token.kind list -> binary_op option = function
  | [ Token.Star ] -> Some (Arithmetic Mul)
  | [ Slash ] -> Some (Arithmetic Div)
  | [ Percent ] -> Some (Arithmetic Rem)
  | [ Plus ] -> Some (Arithmetic Add)
  | [ Minus ] -> Some (Arithmetic Sub)
  | [ Shl ] -> Some (Arithmetic Shl)
  | [ Gt; Gt ] -> Some (Arithmetic Shr)
  | [ Lt ] -> Some (Comparison Lt)
  | [ Gt ] -> Some (Comparison Gt)
  | [ Le ] -> Some (Comparison Le)
  | [ Gt; Eq ] -> Some (Comparison Ge)
  | [ EqEq ] -> Some (Comparison Eq)
  | [ Ne ] -> Some (Comparison Ne)
  | [ Amp ] -> Some (Arithmetic Bit_and)
  | [ Caret ] -> Some (Arithmetic Bit_xor)
  | [ Bar ] -> Some (Arithmetic Bit_or)
  | [ AmpAmp ] -> Some Logical_and
  | [ BarBar ] -> Some Logical_or
  | [ QuestionQuestion ] -> Some Null_coalesce
  | _ -> None

let prefix_op : Token.kind list -> prefix_op option = function
  | [ Token.PlusPlus ] -> Some Pre_increment
  | [ MinusMinus ] -> Some Pre_decrement
  | [ Amp ] -> Some Address_of
  | [ Star ] -> Some Dereference
  | [ Plus ] -> Some Plus
  | [ Minus ] -> Some Negate
  | [ Tilde ] -> Some Bit_not
  | [ Bang ] -> Some Not
  | _ -> None

let postfix_op : Token.kind list -> postfix_op option = function
  | [ Token.PlusPlus ] -> Some Post_increment
  | [ MinusMinus ] -> Some Post_decrement
  | [ Bang ] -> Some Assert_present
  | _ -> None

module Expr_prefix = struct
  let op n = prefix_op (operator n)
  let operand n = first_child_view expr n
end

module Expr_postfix = struct
  let op n = postfix_op (operator n)
  let operand n = first_child_view expr n
end

module Expr_binary = struct
  let lhs = first_expr
  let op n = binary_op (operator n)
  let rhs = second_expr
end

module Expr_cond = struct
  let condition = first_expr
  let then_ = second_expr
  let else_ = third_expr
end

module Expr_call = struct
  let callee n = first_child_view expr n
  let args n = within Cst.ArgList (child_views expr) n
end

module Expr_index = struct
  let base = first_expr
  let index = second_expr
end

module Expr_member = struct
  let base n = first_child_view expr n
  let name = ident
end

module Expr_slice = struct
  let base n = elements n |> take_until Token.LBracket |> first expr
  let low n = n |> after Token.LBracket |> take_until Token.DotDot |> first expr
  let high n = n |> after Token.DotDot |> first expr
end

module Expr_sizeof = struct
  let operand n = first_child_view operand n
end

module Expr_alignof = struct
  let operand n = first_child_view operand n
end

module Expr_compound = struct
  let ty n = first_child_view operand n
  let initializer_ n = child Cst.EBraced n
end

module Expr_cast = struct
  let ty n = first_child_view operand n
  let operand n = n |> after Token.RParen |> first expr
end

module Expr_macro = struct
  let name n =
    child_token (function Token.Macro_name _ -> true | _ -> false) n

  let arguments n =
    match (child Cst.MacroArgs n, child Cst.ELit n) with
    | Some args, _ -> Arguments (child_views operand args)
    | None, Some string -> String_argument string
    | None, None -> No_arguments
end

module Expr_braced = struct
  let items = children Cst.InitItem
end

module Init_item = struct
  let designators = children Cst.Designator
  let value n = first_child_view expr n
end

module Designator = struct
  let designation n =
    match (ident n, n |> after Token.LBracket |> first expr) with
    | Some name, _ -> Some (Designate_member name)
    | None, Some index -> Some (Designate_index index)
    | None, None -> None
end
