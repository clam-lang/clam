open Ast

type conversion = As | Trunc | Narrow

let conversion macro =
  match Expr_macro.name macro with
  | Some { kind = Macro_name (Name "as"); _ } -> Some As
  | Some { kind = Macro_name (Name "trunc"); _ } -> Some Trunc
  | Some { kind = Macro_name (Name "narrow"); _ } -> Some Narrow
  | _ -> None

let text = function As -> "#as" | Trunc -> "#trunc" | Narrow -> "#narrow"
