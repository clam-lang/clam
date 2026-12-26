type arith =
  | Add
  | Sub
  | Mul
  | Div
  | Rem
  | Shl
  | Shr
  | Bit_and
  | Bit_xor
  | Bit_or

type compare = Lt | Gt | Le | Ge | Eq | Ne

let arith_text = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Rem -> "%"
  | Shl -> "<<"
  | Shr -> ">>"
  | Bit_and -> "&"
  | Bit_xor -> "^"
  | Bit_or -> "|"

let compare_text = function
  | Lt -> "<"
  | Gt -> ">"
  | Le -> "<="
  | Ge -> ">="
  | Eq -> "=="
  | Ne -> "!="

let holds op order =
  match op with
  | Lt -> order < 0
  | Gt -> order > 0
  | Le -> order <= 0
  | Ge -> order >= 0
  | Eq -> order = 0
  | Ne -> order <> 0
