open Ast

type conversion = To_enum

let conversion macro =
  match Expr_macro.name macro with
  | Some { kind = Macro_name (Name "to_enum"); _ } -> Some To_enum
  | _ -> None

let text = function To_enum -> "#to_enum"
