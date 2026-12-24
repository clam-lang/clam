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

let inferred_without_initializer span =
  Diagnostic.error span ~label:"no initializer"
    "a variable declared with `auto` must have an initializer"

let inferred_several span =
  Diagnostic.error span ~label:"a second variable"
    "a declaration with `auto` must declare one variable"

let nothing_to_leave span =
  Diagnostic.error span ~label:"nothing to leave"
    "`break` must be inside a loop or a `switch`"

let nothing_to_continue span =
  Diagnostic.error span ~label:"no loop to continue"
    "`continue` must be inside a loop"

let no_such_label span name =
  Diagnostic.error span ~label:"not a label around this"
    (Format.asprintf "no loop or `switch` around this is labeled `%s`" name)

let continue_of_switch span name =
  Diagnostic.error span ~label:"labels a `switch`"
    (Format.asprintf "`continue %s;` must name a loop" name)

let label_twice span name ~earlier =
  Diagnostic.error span ~label:"used again here"
    ~related:[ (earlier, "first used here") ]
    (Format.asprintf "the label `%s` is used twice in one function" name)

let misplaced_fallthrough span =
  Diagnostic.error span ~label:"not at the end of a case"
    "`fallthrough;` must be the last statement of a case that another case \
     follows"

let case_twice span ~earlier =
  Diagnostic.error span ~label:"the same value again"
    ~related:[ (earlier, "first used here") ]
    "each `case` of a `switch` must have a different value"

let default_twice span ~earlier =
  Diagnostic.error span ~label:"a second `default`"
    ~related:[ (earlier, "the first one") ]
    "a `switch` must have at most one `default`"

let must_be_constant what span (error : Constant.error) =
  let because label =
    Some
      (Diagnostic.error span ~label
         (Format.asprintf "%s must be a constant expression" what))
  in
  match error with
  | Not_constant -> because "not constant"
  | Undefined undefined -> because (undefined_label undefined)
  | Already_reported -> None

let not_constant = must_be_constant "the initializer of a module's variable"
let case_not_constant = must_be_constant "the value of a `case`"
