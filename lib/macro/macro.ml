open Ast

type conversion = As | Trunc | Narrow | To_enum

let conversion macro =
  match Expr_macro.name macro with
  | Some { kind = Macro_name (Name "as"); _ } -> Some As
  | Some { kind = Macro_name (Name "trunc"); _ } -> Some Trunc
  | Some { kind = Macro_name (Name "narrow"); _ } -> Some Narrow
  | Some { kind = Macro_name (Name "to_enum"); _ } -> Some To_enum
  | _ -> None

let text = function
  | As -> "#as"
  | Trunc -> "#trunc"
  | Narrow -> "#narrow"
  | To_enum -> "#to_enum"
