module Node = Cst.Node
open Ast_intf.Types
open Cast
open Children

module Expr_lit = struct
  let tokens n = kid_tokens (fun _ -> true) n
end

module Expr_path = struct
  let path n = child Cst.Path n
  let type_args n = Option.map type_args (child Cst.TypeArgs n)
end

module Expr_paren = struct
  let inner n = first_kid expr n
end

let operator n =
  syntax n |> Node.tokens |> List.map (fun (t : Node.token) -> t.token.kind)

let binary_op : Token.kind list -> binary_op option = function
  | [ Token.Star ] -> Some Mul
  | [ Slash ] -> Some Div
  | [ Percent ] -> Some Rem
  | [ Plus ] -> Some Add
  | [ Minus ] -> Some Sub
  | [ Shl ] -> Some Shl
  | [ Gt; Gt ] -> Some Shr
  | [ Lt ] -> Some Lt
  | [ Gt ] -> Some Gt
  | [ Le ] -> Some Le
  | [ Gt; Eq ] -> Some Ge
  | [ EqEq ] -> Some Eq
  | [ Ne ] -> Some Ne
  | [ Amp ] -> Some Bit_and
  | [ Caret ] -> Some Bit_xor
  | [ Bar ] -> Some Bit_or
  | [ AmpAmp ] -> Some And
  | [ BarBar ] -> Some Or
  | _ -> None

let assign_op : Token.kind list -> assign_op option = function
  | [ Token.Eq ] -> Some Assign
  | [ StarEq ] -> Some (Compound Mul)
  | [ SlashEq ] -> Some (Compound Div)
  | [ PercentEq ] -> Some (Compound Rem)
  | [ PlusEq ] -> Some (Compound Add)
  | [ MinusEq ] -> Some (Compound Sub)
  | [ ShlEq ] -> Some (Compound Shl)
  | [ Gt; Gt; Eq ] -> Some (Compound Shr)
  | [ AmpEq ] -> Some (Compound Bit_and)
  | [ CaretEq ] -> Some (Compound Bit_xor)
  | [ BarEq ] -> Some (Compound Bit_or)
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
  | _ -> None

module Expr_prefix = struct
  let op n = prefix_op (operator n)
  let operand n = first_kid expr n
end

module Expr_postfix = struct
  let op n = postfix_op (operator n)
  let operand n = first_kid expr n
end

module Expr_binary = struct
  let lhs = nth_expr 0
  let op n = binary_op (operator n)
  let rhs = nth_expr 1
end

module Expr_assign = struct
  let target = nth_expr 0
  let op n = assign_op (operator n)
  let value = nth_expr 1
end

module Expr_cond = struct
  let condition = nth_expr 0
  let then_ = nth_expr 1
  let else_ = nth_expr 2
end

module Expr_call = struct
  let callee n = first_kid expr n
  let args n = child Cst.ArgList n |> Option.fold ~none:[] ~some:(all_kids expr)
end

module Expr_index = struct
  let base = nth_expr 0
  let index = nth_expr 1
end

module Expr_field = struct
  let base n = first_kid expr n

  let access n =
    token_as
      (function
        | Token.Dot -> Some Access
        | Token.QuestionDot -> Some Optional_access
        | _ -> None)
      n

  let name = ident
end

module Expr_slice = struct
  let base n = kids n |> take_until [ Token.LBracket ] |> first expr

  let low n =
    n |> after [ Token.LBracket ] |> take_until [ Token.DotDot ] |> first expr

  let high n = n |> after [ Token.DotDot ] |> first expr
end

module Expr_sizeof = struct
  let operand n = first_kid operand n
end

module Expr_alignof = struct
  let operand n = first_kid operand n
end

module Expr_compound = struct
  let ty n = first_kid operand n
  let initializer_ n = child Cst.EBraced n
end

module Expr_macro = struct
  let name n = kid_token (function Token.Macro_name _ -> true | _ -> false) n

  let arguments n =
    match (child Cst.MacroArgs n, child Cst.ELit n) with
    | Some args, _ -> Arguments (all_kids operand args)
    | None, Some string -> String_argument string
    | None, None -> No_arguments
end

module Expr_braced = struct
  let items = children Cst.InitItem
end

module Init_item = struct
  let designators = children Cst.Designator
  let value n = first_kid expr n
end

module Designator = struct
  let designation n =
    match (ident n, first_kid expr n) with
    | Some name, _ -> Some (Designate_member name)
    | None, Some index -> Some (Designate_index index)
    | None, None -> None
end
