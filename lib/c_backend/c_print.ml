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
  if Floating.is_finite value then
    Format.fprintf ppf "(%a%s)" Floating.pp_value value suffix
  else
    let is_nan = Floating.compare Ne value value in
    Format.fprintf ppf "(%s__builtin_%s%s(%s))"
      (if Floating.is_negative value then "-" else "")
      (if is_nan then "nan" else "inf")
      suffix
      (if is_nan then {|""|} else "")

(* `??/` was a backslash in C before C23, and compilers warn about it. So a `?` is
   written as `\?`. *)
let pp_string ppf text =
  let pp_char ppf = function
    | ('"' | '\\' | '?') as c -> Format.fprintf ppf "\\%c" c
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

(* The part of a declaration around the name, which is made from the inside out.
   For a pointer `p` to an array of 3 pointers to `int`:

   {v
   Pointer (Array (Pointer Integer, 3))      p
   Array (Pointer Integer, 3)                *p
   Pointer Integer                           ( *p)[3]
   Integer                                   *( *p)[3]
   v}

   What comes after a name binds more tightly than the `*` before it, so there
   are parentheses between the two. *)
type declarator =
  | Declared of string  (** also none, for a type alone *)
  | Pointed_to of { stars : string; name : string }

let followed_by declarator text =
  match declarator with
  | Declared name -> Declared (name ^ text)
  | Pointed_to { stars; name } ->
      let space = if String.ends_with ~suffix:"*" stars then "" else " " in
      Declared (String.concat "" [ "("; stars; space; name; ")"; text ])

(* The stars are beside the type, as in `int** p`. *)
let pp_declarator ppf declarator =
  let pp_name ppf name = if name <> "" then Format.fprintf ppf " %s" name in
  match declarator with
  | Declared name -> pp_name ppf name
  | Pointed_to { stars; name } -> Format.fprintf ppf "%s%a" stars pp_name name

let pointed_to qualifiers declarator =
  let star =
    match Option.bind qualifiers Qualifier.qualifiers_text with
    | None -> "*"
    | Some text -> "* " ^ text
  in
  match declarator with
  | Declared name -> Pointed_to { stars = star; name }
  | Pointed_to { stars; name } -> Pointed_to { stars = star ^ stars; name }

(* A qualifier comes before a type, as in `const int`, but after a pointer, as in
   `int* const`. Before it, it would be about what the pointer points to. One of
   an array is that of its elements. *)
let rec pp_declared declarator ppf ty =
  let pp_named text =
    Format.pp_print_string ppf text;
    pp_declarator ppf declarator
  in
  match ty with
  | Void -> pp_named "void"
  | Bool -> pp_named "bool"
  | Integer ty ->
      Format.fprintf ppf "%a%a" Integer.pp ty pp_declarator declarator
  | Floating ty ->
      Format.fprintf ppf "%a%a" Floating.pp ty pp_declarator declarator
  | Struct name -> pp_named ("struct " ^ name)
  | Union name -> pp_named ("union " ^ name)
  | Typedef name -> pp_named name
  | Pointer ty -> pp_declared (pointed_to None declarator) ppf ty
  | Qualified (qualifiers, Pointer ty) ->
      pp_declared (pointed_to (Some qualifiers) declarator) ppf ty
  | Qualified (qualifiers, Array (element, length)) ->
      pp_declared declarator ppf
        (Array (Qualified (qualifiers, element), length))
  | Qualified (qualifiers, ty) ->
      Qualifier.qualifiers_text qualifiers
      |> Option.iter (Format.fprintf ppf "%s ");
      pp_declared declarator ppf ty
  | Array (element, length) ->
      let length = Format.asprintf "[%d]" length in
      pp_declared (followed_by declarator length) ppf element
  | Function { result; params; is_variadic } ->
      let params = Format.asprintf "%a" pp_params (params, is_variadic) in
      pp_declared (followed_by declarator params) ppf result
  | Header_type text -> pp_named text

and pp_params ppf (params, is_variadic) =
  Format.fprintf ppf "(%a%s)" (pp_commas pp_ty) params
    (if is_variadic then ", ..." else "")

and pp_ty ppf ty = pp_declared (Declared "") ppf ty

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
  | Sizeof ty -> Format.fprintf ppf "sizeof(%a)" pp_ty ty
  | Offsetof (ty, member) ->
      Format.fprintf ppf "__builtin_offsetof(%a, %s)" pp_ty ty member
  (* `(s.f)(1)` calls the member also if the header has a macro `f(x)`. *)
  | Call ((Member _ as callee), args) ->
      Format.fprintf ppf "(%a)(%a)" pp_expr callee (pp_commas pp_expr) args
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

let pp_declaration ppf (ty, name) = pp_declared (Declared name) ppf ty
