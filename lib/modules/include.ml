open Ast

type t =
  | Module of Module_contents_intf.Types.module_name
  | C_headers of string list
  | Source_extension of string
  | Several_modules
  | Malformed

let literal_text literal =
  match Expr_lit.tokens literal with
  | [ { Token.kind = String { prefix = Plain; text }; _ } ] -> Some text
  | _ -> None

let argument_text = function
  | Operand_expr (Expr_lit literal) -> literal_text literal
  | Operand_expr _ | Operand_type _ | Operand_type_or_expr _ -> None

let argument_texts macro =
  match Expr_macro.arguments macro with
  | No_arguments -> []
  | String_argument literal -> [ literal_text literal ]
  | Arguments operands -> List.map argument_text operands

let without_brackets name =
  let length = String.length name in
  if length >= 2 && name.[0] = '<' && name.[length - 1] = '>' then
    Some (String.slice ~start:1 ~stop:(length - 1) name)
  else None

let extension name =
  Filename.extension (Option.value (without_brackets name) ~default:name)

let of_name name =
  match (extension name, without_brackets name) with
  | "", None -> Module (Beside name)
  | "", Some name -> Module (In_include_paths name)
  | ((".clm" | ".clmi") as extension), _ -> Source_extension extension
  | _ -> C_headers [ name ]

let is_c_header name =
  match of_name name with
  | C_headers _ -> true
  | Module _ | Source_extension _ | Several_modules | Malformed -> false

let of_macro macro =
  let texts = argument_texts macro in
  match List.filter_map Fun.id texts with
  | names when List.compare_lengths names texts <> 0 -> Malformed
  | [] -> Malformed
  | [ name ] -> of_name name
  | names when List.for_all is_c_header names -> C_headers names
  | _ -> Several_modules

let is_include macro =
  match Expr_macro.name macro with
  | Some { kind = Macro_name (Name "include"); _ } -> true
  | Some _ | None -> false
