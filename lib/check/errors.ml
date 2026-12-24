module Diagnostic = Source.Diagnostic

let conversion_note ~expected ~found =
  match (expected, found) with
  | Ty.Int, Ty.Bool -> [ "write the conversion: `#as(int, ...)`" ]
  | Ty.Bool, Ty.Int -> [ "compare it: `... != 0`" ]
  | (Ty.Int | Bool | Void | Error), _ -> []

let mismatch span ~expected ~found =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp found)
    ~notes:(conversion_note ~expected ~found)
    (Format.asprintf "expected a value of type `%a`" Ty.pp expected)

let operands_differ span ~operator ~lhs ~rhs =
  Diagnostic.error span
    ~label:(Format.asprintf "`%a` and `%a`" Ty.pp lhs Ty.pp rhs)
    (Format.asprintf "both operands of `%s` must have the same type" operator)

let arithmetic_on_bool span =
  Diagnostic.error span ~label:"arithmetic on `bool`"
    ~notes:[ "convert it first: `#as(int, ...)`" ]
    "the operands of an arithmetic operator must not be `bool`"

let does_not_fit span ty =
  Diagnostic.error span ~label:"does not fit"
    (Format.asprintf "the value of a literal must fit its type, `%a`" Ty.pp ty)

let not_a_value span =
  Diagnostic.error span ~label:"has type `void`"
    "a value of type `void` must not be used"

let not_a_function span =
  Diagnostic.error span ~label:"a variable" "only a function can be called"

let not_a_name span =
  Diagnostic.not_implemented span "calls of anything but a function's name are"

let argument_count span ~signature ~found =
  Diagnostic.error span
    ~label:(Format.asprintf "%d given" found)
    (Format.asprintf "a function of type `%a` must be called with %d argument%s"
       Ty.pp_signature signature
       (List.length signature.params)
       (match signature.params with [ _ ] -> "" | _ -> "s"))

let not_a_variable span =
  Diagnostic.error span ~label:"not a variable"
    "only a variable can be assigned to"

let return_without_value span result =
  Diagnostic.error span ~label:"no value"
    (Format.asprintf "a function that returns `%a` must return a value" Ty.pp
       result)

let return_with_value span =
  Diagnostic.error span ~label:"a value"
    "a function that returns `void` must not return a value"

let end_without_return span result =
  Diagnostic.error span ~label:"the end can be reached"
    (Format.asprintf
       "every path through a function that returns `%a` must return a value"
       Ty.pp result)

let undefined_label : Constant.undefined -> string = function
  | Overflow -> "overflows"
  | Division_by_zero -> "divides by zero"
  | Shift_count -> "shifts by a count out of range"
  | Shift_of_negative -> "shifts a negative number left"

let not_constant span (error : Constant.error) =
  let because label =
    Some
      (Diagnostic.error span ~label
         "the initializer of a module's variable must be a constant expression")
  in
  match error with
  | Not_constant -> because "not constant"
  | Undefined undefined -> because (undefined_label undefined)
  | Already_reported -> None
