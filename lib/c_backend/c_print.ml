open C_ast

(* A constant of a type narrower than `int` has no suffix, and C converts it. *)
let suffix : Integer.t -> string = function
  | Plain_char _ | Ranked ((Char | Short), _) | Ranked (Int, Signed) -> ""
  | Ranked (Int, Unsigned) -> "U"
  | Ranked (Long, Signed) -> "L"
  | Ranked (Long, Unsigned) -> "UL"
  | Ranked (Long_long, Signed) -> "LL"
  | Ranked (Long_long, Unsigned) -> "ULL"

(* C has no negative constants, only `-` and a constant. The smallest `int` would
   be `-` and 2147483648, which is not an `int`, so it is written as
   `(-2147483647 - 1)`. *)
let pp_integer ppf ty value =
  let suffix = suffix ty in
  if Z.sign value >= 0 then Format.fprintf ppf "%a%s" Z.pp_print value suffix
  else if Z.equal value (Integer.min ty) then
    Format.fprintf ppf "(%a%s - 1)" Z.pp_print (Z.succ value) suffix
  else Format.fprintf ppf "(%a%s)" Z.pp_print value suffix

(* In hexadecimal, which is exact: `0.5f` is `(0x1p-1f)`. C has no literal for an
   infinity or a NaN, which are calls of a builtin of the compiler. *)
let pp_floating (ty : Floating.t) ppf value =
  let suffix =
    match ty with Float -> "f" | Double -> "" | Long_double _ -> "l"
  in
  let is_less = Floating.compare Lt value Floating.zero in
  if Floating.is_finite value then
    Format.fprintf ppf "(%a%s)" Floating.pp_value value suffix
  else if is_less || Floating.compare Gt value Floating.zero then
    Format.fprintf ppf "(%s__builtin_inf%s())"
      (if is_less then "-" else "")
      suffix
  else Format.fprintf ppf "__builtin_nan%s(\"\")" suffix

let pp_string ppf text =
  let pp_char ppf = function
    | ('"' | '\\') as c -> Format.fprintf ppf "\\%c" c
    | ' ' .. '~' as c -> Format.pp_print_char ppf c
    | c -> Format.fprintf ppf "\\%03o" (Char.code c)
  in
  Format.fprintf ppf "\"%a\"" (fun ppf -> String.iter (pp_char ppf)) text

(* Hexadecimal escapes have no end of their own, so each unit is a literal,
   and C joins them: `u"hi"` is `u"" u"h" u"i"`. *)
let pp_wide_units prefix ppf units =
  Format.fprintf ppf "%s\"\"" prefix;
  Iarray.iter (Format.fprintf ppf " %s\"\\x%x\"" prefix) units

let pp_commas pp ppf list =
  let pp_sep ppf () = Format.pp_print_string ppf ", " in
  Format.pp_print_list ~pp_sep pp ppf list

let unary_text = function
  | Address -> "&"
  | Deref -> "*"
  | Negate -> "-"
  | Bit_not -> "~"
  | Not -> "!"

let binary_text = function
  | Arith op -> Operator.arith_text op
  | Compare op -> Operator.compare_text op
  | Floating_arith op -> Floating.operator_text op

(* A qualifier comes before a type, as in `const int`, but after a pointer, as in
   `int* const`. Before it, it would be about what the pointer points to. *)
let rec pp_ty ppf = function
  | Void -> Format.pp_print_string ppf "void"
  | Bool -> Format.pp_print_string ppf "bool"
  | Integer ty -> Integer.pp ppf ty
  | Floating ty -> Floating.pp ppf ty
  | Struct name -> Format.fprintf ppf "struct %s" name
  | Union name -> Format.fprintf ppf "union %s" name
  | Typedef name -> Format.pp_print_string ppf name
  | Pointer ty -> Format.fprintf ppf "%a*" pp_ty ty
  | Qualified (qualifiers, ty) -> (
      match (Qualifier.qualifiers_text qualifiers, ty) with
      | None, _ -> pp_ty ppf ty
      | Some text, Pointer _ -> Format.fprintf ppf "%a %s" pp_ty ty text
      | Some text, _ -> Format.fprintf ppf "%s %a" text pp_ty ty)
  | Array (element, length) -> Format.fprintf ppf "%a[%d]" pp_ty element length
  | Pointer_to_function { result; params; is_variadic } ->
      Format.fprintf ppf "%a (*)(%a%s)" pp_ty result (pp_commas pp_ty) params
        (if is_variadic then ", ..." else "")
  | Typeof expr -> Format.fprintf ppf "typeof(%a)" pp_expr expr
  | Typeof_header text -> Format.fprintf ppf "typeof(%s)" text

and pp_expr ppf = function
  | Name name -> Format.pp_print_string ppf name
  | Header_name text -> Format.fprintf ppf "(%s)" text
  | Bool_literal value -> Format.pp_print_bool ppf value
  | Integer_literal (ty, value) -> pp_integer ppf ty value
  | Floating_literal (ty, value) -> pp_floating ty ppf value
  | Text (Bytes text) -> pp_string ppf text
  | Text (Units { prefix; units }) -> pp_wide_units prefix ppf units
  | Unary (op, e) -> Format.fprintf ppf "(%s%a)" (unary_text op) pp_expr e
  | Binary (a, op, b) ->
      Format.fprintf ppf "(%a %s %a)" pp_expr a (binary_text op) pp_expr b
  | Cast (ty, e) -> Format.fprintf ppf "((%a)%a)" pp_ty ty pp_expr e
  | Alignof ty -> Format.fprintf ppf "alignof(%a)" pp_ty ty
  | Call (callee, args) ->
      Format.fprintf ppf "%a(%a)" pp_expr callee (pp_commas pp_expr) args
  | Member (e, name) -> Format.fprintf ppf "%a.%s" pp_expr e name
  | Index (e, index) -> Format.fprintf ppf "%a[%a]" pp_expr e pp_expr index
  | Compound (ty, items) ->
      Format.fprintf ppf "(%a)%a" pp_ty ty pp_init_items items

and pp_init ppf = function
  | Value e -> pp_expr ppf e
  | Braces items -> pp_init_items ppf items

and pp_init_items ppf items =
  Format.fprintf ppf "{%a}" (pp_commas pp_init_item) items

and pp_init_item ppf { designator; init } =
  Option.iter (Format.fprintf ppf ".%s = ") designator;
  pp_init ppf init
