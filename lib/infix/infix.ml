type t =
  | Binary of { width : int; level : int }
  | Assignment of { width : int }
  | Conditional
  | Null_coalesce

let assignment_level = 1
let conditional_level = 2
let null_coalesce_level = 3

let level = function
  | Binary { level; _ } -> level
  | Assignment _ -> assignment_level
  | Conditional -> conditional_level
  | Null_coalesce -> null_coalesce_level

let binary level = Some (Binary { width = 1; level })

(* `>` is always one token. `>>`, `>=` and `>>=` are `>` and `=` tokens with
   nothing between them. The width is how many tokens the operator is: 2 for
   the `>>` of `a >> 1`, and 1 for each `>` of `a > > 1`. *)
let gt_operator ~joined =
  match (joined 1 Token.Gt, joined 1 Token.Eq) with
  | true, _ when joined 2 Token.Eq -> Assignment { width = 3 }
  | true, _ -> Binary { width = 2; level = 11 }
  | false, true -> Binary { width = 2; level = 10 }
  | false, false -> Binary { width = 1; level = 10 }

let read (first : Token.kind) ~joined =
  match first with
  | Star | Slash | Percent -> binary 13
  | Plus | Minus -> binary 12
  | Shl -> binary 11
  | Gt -> Some (gt_operator ~joined)
  | Lt | Le -> binary 10
  | EqEq | Ne -> binary 9
  | Amp -> binary 8
  | Caret -> binary 7
  | Bar -> binary 6
  | AmpAmp -> binary 5
  | BarBar -> binary 4
  | QuestionQuestion -> Some Null_coalesce
  | Question -> Some Conditional
  | Eq | StarEq | SlashEq | PercentEq | PlusEq | MinusEq | ShlEq | AmpEq
  | CaretEq | BarEq ->
      Some (Assignment { width = 1 })
  | _ -> None
