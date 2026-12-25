open Ast

type conversion = Cast | To_enum

let conversion macro =
  match Expr_macro.name macro with
  | Some { kind = Macro_name (Name "cast"); _ } -> Some Cast
  | Some { kind = Macro_name (Name "to_enum"); _ } -> Some To_enum
  | _ -> None

let text = function Cast -> "#cast" | To_enum -> "#to_enum"
