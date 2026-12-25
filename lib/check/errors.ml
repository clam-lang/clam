module Diagnostic = Source.Diagnostic

(* Two types for one message: with their modules when the names are the same. *)
let pair a b =
  let text = Format.asprintf "%a" Ty.pp in
  if String.equal (text a) (text b) then
    ( Format.asprintf "%a" Ty.pp_qualified a,
      Format.asprintf "%a" Ty.pp_qualified b )
  else (text a, text b)

let use_nullptr = "the null pointer is written `nullptr`"

let may_be_null =
  "it may be null: check it first, as in `if (p)`, or write `p!` where it \
   never is"

let written_as ty =
  Format.asprintf "write the conversion: `#as(%a, ...)`" Ty.pp ty

let may_lose ty =
  Format.asprintf
    "a value may not fit: `#narrow(%a, ...)` checks that it does, and `#trunc` \
     keeps its low bits"
    Ty.pp ty

let may_lose_fraction ty =
  Format.asprintf
    "a value may not fit: `#trunc(%a, ...)` drops its fraction, and `#narrow` \
     checks that it has none"
    Ty.pp ty

let written_to_enum ty =
  Format.asprintf
    "`#to_enum(%a, ...)` converts an integer, and checks that an enumerator \
     has its value"
    Ty.pp ty

let through_integer underlying =
  Format.asprintf "convert it to an integer first: `#as(%a, ...)`" Integer.pp
    underlying

(* What can be said of a number that is converted to another type of number. *)
let number_note ~(from : Ty.t) ~(into : Ty.t) =
  match (from, into) with
  | _ when Ty.converts ~from ~into -> [ written_as into ]
  | _, Enum _ -> [ written_to_enum into ]
  | Enum { underlying; _ }, Integer _ -> [ through_integer underlying ]
  | Integer _, Integer _ -> [ may_lose into ]
  | Floating _, Integer _ -> [ may_lose_fraction into ]
  | _ -> []

let compare_with_zero = "compare it: `... != 0`"

(* Whether the types would convert if what is pointed to had no qualifiers. *)
let loses_qualifiers ~expected ~found =
  let without_qualifiers : Ty.t -> Ty.t = function
    | Pointer { ty; _ } -> Pointer (Ty.mutable_ (Ty.copied ty))
    | Slice { ty; _ } | Array { element = { ty; _ }; _ } ->
        Slice (Ty.mutable_ (Ty.copied ty))
    | ty -> ty
  in
  let from = without_qualifiers found in
  Ty.agrees from expected || Ty.coerces ~from ~into:expected

let rec pointee_qualifiers : Ty.t -> Ty.qualifiers = function
  | Pointer { qualifiers; _ }
  | Slice { qualifiers; _ }
  | Array { element = { qualifiers; _ }; _ } ->
      qualifiers
  | Optional ty -> pointee_qualifiers ty
  | Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Error ->
      Ty.unqualified

let lost_qualifiers ~expected ~found =
  let kept = pointee_qualifiers expected and had = pointee_qualifiers found in
  let const =
    if had.constness <> kept.constness && had.constness = Const then [ "const" ]
    else []
  in
  if had.volatility <> kept.volatility && had.volatility = Volatile then
    const @ [ "volatile" ]
  else const

(* A character of a C string, which can be `const`. *)
let is_char ({ ty; _ } : Ty.slot) =
  match ty with Integer (Plain_char _) -> true | _ -> false

let conversion_note ~(expected : Ty.t) ~(found : Ty.t) =
  match (expected, found) with
  | (Integer _ | Floating _), (Integer _ | Floating _ | Bool | Enum _)
  | Enum _, Integer _ ->
      number_note ~from:found ~into:expected
  | Bool, (Integer _ | Floating _) -> [ compare_with_zero ]
  | (Pointer _ | Optional _), Integer _ -> [ use_nullptr ]
  | Pointer _, Optional _ -> [ may_be_null ]
  | (Pointer a | Optional (Pointer a)), Slice b when is_char a && is_char b ->
      [ "a slice has no NUL after it: a C string is written `c\"...\"`" ]
  | (Pointer _ | Optional _ | Slice _), _ when loses_qualifiers ~expected ~found
    ->
      lost_qualifiers ~expected ~found
      |> List.map (Format.asprintf "a conversion must not remove `%s`")
  | Pointer _, Nullptr -> [ "a pointer that may be null is a `T*?`" ]
  | Struct a, Struct b
    when Option.is_none (Ty.Body_id.name a)
         && Option.is_none (Ty.Body_id.name b) ->
      [ "each `struct { ... }` that is written is a type of its own" ]
  | Union a, Union b
    when Option.is_none (Ty.Body_id.name a)
         && Option.is_none (Ty.Body_id.name b) ->
      [ "each `union { ... }` that is written is a type of its own" ]
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ),
      _ ) ->
      []

let mismatch span ~expected ~found =
  let expected_text, found_text = pair expected found in
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%s`" found_text)
    ~notes:(conversion_note ~expected ~found)
    (Format.asprintf "expected a value of type `%s`" expected_text)

let operands_note ~(lhs : Ty.t) ~(rhs : Ty.t) =
  match (lhs, rhs) with
  | (Pointer _ | Optional _), Integer _ | Integer _, (Pointer _ | Optional _) ->
      [ use_nullptr ]
  | Integer a, Integer b when Integer.contains a b -> [ written_as lhs ]
  | Integer a, Integer b when Integer.contains b a -> [ written_as rhs ]
  | Integer _, Integer _ -> [ "neither type has every value of the other" ]
  | Floating a, Floating b -> [ written_as (Floating (Floating.wider a b)) ]
  | Floating _, Integer _ -> [ written_as lhs ]
  | Integer _, Floating _ -> [ written_as rhs ]
  | Enum { underlying; _ }, Integer _ | Integer _, Enum { underlying; _ } ->
      [ through_integer underlying ]
  | Pointer _, Nullptr | Nullptr, Pointer _ -> [ "a `T*` is never null" ]
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ),
      _ ) ->
      []

let operands_differ span ~operator ~lhs ~rhs =
  let lhs_text, rhs_text = pair lhs rhs in
  Diagnostic.error span
    ~label:(Format.asprintf "`%s` and `%s`" lhs_text rhs_text)
    ~notes:(operands_note ~lhs ~rhs)
    (Format.asprintf "both operands of `%s` must have the same type" operator)

let no_arithmetic span (ty : Ty.t) =
  let notes =
    match ty with
    | Enum { underlying; _ } -> [ through_integer underlying ]
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
    | Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
    | Slice _ | Error ->
        []
  in
  Diagnostic.error span
    ~label:(Format.asprintf "arithmetic on `%a`" Ty.pp ty)
    ~notes "the operands of an arithmetic operator must be numbers"

let not_for_floating span ~operator ty =
  Diagnostic.error span
    ~label:(Format.asprintf "of `%a`" Ty.pp ty)
    (Format.asprintf "the operands of `%s` must be integers" operator)

let not_comparable span ~operator ty =
  Diagnostic.error span
    ~label:(Format.asprintf "compares two `%a`" Ty.pp ty)
    (Format.asprintf "the operands of `%s` must be numbers, `bool`s or pointers"
       operator)

let functions_in_order span ~operator =
  Diagnostic.error span ~label:"compares pointers to functions"
    (Format.asprintf
       "`%s` must not compare pointers to functions, which have no order"
       operator)

let not_a_condition span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    "a condition must be a number, a `bool` or a pointer"

let not_switchable span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    "a `switch` must be on an integer, a `bool`, an enum or an enum union"

let type_as_value span =
  Diagnostic.error span ~label:"a type" "expected a value"

(* Pointers and members *)

let not_a_pointer span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    "only a pointer can be dereferenced"

let void_pointer span =
  Diagnostic.error span ~label:"has type `void*`"
    "a `void*` must not be dereferenced"

let optional_pointer span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    ~notes:[ may_be_null ] "a pointer that may be null must not be dereferenced"

let not_optional span ~operator ty =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    (Format.asprintf "the operand of `%s` must be a pointer that may be null"
       operator)

let unset span name (ty : Ty.t) =
  let notes =
    match ty with
    | Union _ -> [ "a union is assigned to as a whole: `{ .member = ... }`" ]
    | Struct _ -> [ "a struct is assigned to as a whole, not by its members" ]
    | Array _ -> [ "an array is assigned to as a whole, not by its elements" ]
    | Enum_union _ | Slice _ | Integer _ | Floating _ | Bool | Void | Pointer _
    | Optional _ | Nullptr | Function _ | Enum _ | Abstract _ | Error ->
        []
  in
  Diagnostic.error span ~label:"may not have a value yet" ~notes
    (Format.asprintf "`%s` must be assigned before it is used" name)

let no_initializer span =
  Diagnostic.error span ~label:"no initializer"
    "a module's variable must have an initializer"

let no_address span =
  Diagnostic.error span ~label:"has no address"
    "`&` must be applied to a variable, a member, an element or what a pointer \
     points to"

let address_of_bits span =
  Diagnostic.error span ~label:"a bit-field"
    "a bit-field has no address, and must not be pointed to"

let address_of_unaligned span =
  Diagnostic.error span ~label:"in a packed C type"
    ~notes:[ "copy it to a variable, and point to that" ]
    "what may not be aligned must not be pointed to"

let no_members span (ty : Ty.t) =
  let notes =
    match ty with
    | Enum_union _ ->
        [ "what an enum union holds is read with `switch`: `case .c(x):`" ]
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
    | Function _ | Enum _ | Struct _ | Union _ | Abstract _ | Array _ | Slice _
    | Error ->
        []
  in
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    ~notes "only a struct or a slice has members"

let no_member span ~name ty =
  Diagnostic.error span ~label:"not a member"
    (Format.asprintf "`%a` has no member `%s`" Ty.pp ty name)

(* Arrays and slices *)

let has_type span ty message =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    message

let not_indexable span ty =
  has_type span ty "only an array, a slice or a pointer can be indexed"

let not_sliceable span ty =
  has_type span ty "only an array or a slice can be sliced"

let no_elements_of_function span ty =
  has_type span ty "a pointer to a function must not be indexed or sliced"

let not_an_index span ty = has_type span ty "an index must be an integer"

let length_not_integer span ty =
  has_type span ty "the length of an array must be an integer"

let enumerator_not_integer span ty =
  has_type span ty "the value of an enumerator must be an integer"

let width_not_integer span ty =
  has_type span ty "the width of a bit-field must be an integer"

let slice_of_value span =
  Diagnostic.not_decided span
    ~notes:[ "assign the array to a variable first" ]
    "a slice of an array that is in no variable is"

let part_of_slice span =
  Diagnostic.not_decided span
    "changing or pointing to the `ptr` or the `len` of a slice is"

let no_slice_member span name =
  Diagnostic.error span ~label:"not a member"
    (Format.asprintf "a slice has `ptr` and `len`, and no member `%s`" name)

let too_many_elements span ty =
  Diagnostic.error span ~label:"no element left for this"
    (Format.asprintf "there must not be more values than `%a` has elements"
       Ty.pp ty)

let missing_elements span ty ~given ~length ~has_zero =
  let notes =
    if has_zero then
      [ Format.asprintf "`{}` makes every element of `%a` zero" Ty.pp ty ]
    else []
  in
  Diagnostic.error span
    ~label:(Format.asprintf "%d of %d" given length)
    ~notes "a braced initializer must give every element a value"

(* Braced initializers *)

let braced_scalar span ty =
  Diagnostic.not_implemented span
    (Format.asprintf "a braced initializer for `%a` is" Ty.pp ty)

let braced_unknown span =
  Diagnostic.error span ~label:"of no known type"
    ~notes:[ "write the type before it: `(T){ ... }`" ]
    "the type of a braced initializer must be known where it is"

let too_many_members span ty =
  Diagnostic.error span ~label:"no member left for this"
    (Format.asprintf "there must not be more values than `%a` has members" Ty.pp
       ty)

(* Why empty braces are not enough, or that they are. *)
let zero_note (without_zero : Ty.field option) =
  match without_zero with
  | None -> "`{}` makes every member zero"
  | Some { name = None; _ } -> failwith "an anonymous member with no zero"
  | Some { name = Some name; slot; _ } ->
      Format.asprintf
        "`{}` cannot make every member zero: `%s` is of type `%a`, which has \
         no zero"
        name Ty.pp_slot slot

type missing = Member of string | One_of of missing list

let rec pp_missing ppf = function
  | Member name -> Format.fprintf ppf "`%s`" name
  | One_of members ->
      Format.fprintf ppf "one of (%a)"
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
           pp_missing)
        members

let missing_members span ~is_empty ~without_zero names =
  let missing = names |> List.map (Format.asprintf "%a" pp_missing) in
  let notes =
    match without_zero with
    | Some _ when not is_empty -> []
    | None | Some _ -> [ zero_note without_zero ]
  in
  Diagnostic.error span
    ~label:(Format.asprintf "missing %s" (String.concat ", " missing))
    ~notes "a braced initializer must give every member a value"

let one_member span ~label ~notes ty =
  Diagnostic.error span ~label ~notes
    (Format.asprintf "a value of `%a`, a union, must give one member" Ty.pp ty)

let no_member_given span ~without_zero ty =
  one_member span ~label:"gives no member" ~notes:[ zero_note without_zero ] ty

let several_members span ty =
  one_member span ~label:"a second value" ~notes:[] ty

let arithmetic_on_bool span =
  Diagnostic.error span ~label:"arithmetic on `bool`"
    ~notes:[ "convert it first: `#as(int, ...)`" ]
    "the operands of an arithmetic operator must not be `bool`"

let does_not_fit span ty =
  Diagnostic.error span ~label:"does not fit"
    (Format.asprintf "the value of a literal must fit its type, `%a`" Ty.pp ty)

let not_exact span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "`%a` does not have this value" Ty.pp ty)
    ~notes:[ "with a `.0` after it, it is the nearest value" ]
    "an integer literal must have its exact value"

let integer_division span ty =
  Diagnostic.error span ~label:"divides two integers"
    ~notes:[ "write `1.0 / 2` to divide as floating numbers" ]
    (Format.asprintf "a division of integer literals must not be used as a `%a`"
       Ty.pp ty)

let text span (error : Text.error) =
  let label, message =
    match error with
    | Unknown_escape escape ->
        (Format.asprintf "`%s`" escape, "an escape sequence must be one of C's")
    | Too_large escape ->
        ( Format.asprintf "`%s` is too large" escape,
          "a numeric escape must fit an element of the literal" )
    | Not_a_character escape ->
        ( Format.asprintf "`%s` is no character" escape,
          "`\\u` and `\\U` must name a Unicode character" )
    | Not_utf8 -> ("not UTF-8", "the text of a literal must be UTF-8")
  in
  Diagnostic.error span ~label message

let too_large span =
  Diagnostic.error span ~label:"does not fit"
    "the value of a literal must fit an integer type"

(* Conversions *)

let conversion_arguments span macro =
  Diagnostic.error span ~label:"not a type and a value"
    (Format.asprintf "`%s` must be given a type and a value: `%s(T, x)`" macro
       macro)

let no_conversion span ~(from : Ty.t) ~(into : Ty.t) =
  let notes =
    match (from, into) with
    | (Integer _ | Floating _ | Enum _), Integer _ | Integer _, Enum _ ->
        number_note ~from ~into
    | (Integer _ | Floating _), Bool -> [ compare_with_zero ]
    | Optional _, Pointer _ -> [ may_be_null ]
    | _ -> []
  in
  let from, into = pair from into in
  Diagnostic.error span
    ~label:(Format.asprintf "from `%s` to `%s`" from into)
    ~notes "`#as` must be given a type that has every value of its operand's"

let not_integers span macro ~(from : Ty.t) ~(into : Ty.t) =
  let notes =
    match (from, into) with
    | (Integer _ | Floating _), Bool -> [ compare_with_zero ]
    | _ when Ty.converts ~from ~into -> [ written_as into ]
    | Integer _, Enum _ | Enum _, Integer _ -> number_note ~from ~into
    | _ -> []
  in
  let from, into = pair from into in
  Diagnostic.error span
    ~label:(Format.asprintf "from `%s` to `%s`" from into)
    ~notes
    (Format.asprintf "`%s` must convert a number to an integer type" macro)

let not_to_enum span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "to `%a`" Ty.pp ty)
    "`#to_enum` must be given an enum to convert to"

let not_from_integer span ~from =
  Diagnostic.error span
    ~label:(Format.asprintf "from `%a`" Ty.pp from)
    "`#to_enum` must convert an integer"

let no_such_enumerator span ty =
  Diagnostic.error span ~label:"has another value"
    (Format.asprintf "the operand must be the value of an enumerator of `%a`"
       Ty.pp ty)

let not_a_value span =
  Diagnostic.error span ~label:"has type `void`"
    "a value of type `void` must not be used"

let not_a_function span =
  Diagnostic.error span ~label:"not a function" "only a function can be called"

let optional_function span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    ~notes:[ may_be_null ]
    "a pointer to a function that may be null must not be called"

let argument_count span ~(signature : Ty.signature) ~found =
  Diagnostic.error span
    ~label:(Format.asprintf "%d given" found)
    (Format.asprintf
       "a function of type `%a` must be called with %s%d argument%s"
       Ty.pp_signature signature
       (if signature.is_variadic then "at least " else "")
       (List.length signature.params)
       (match signature.params with [ _ ] -> "" | _ -> "s"))

let not_for_c span (ty : Ty.t) =
  let notes =
    match ty with
    | Slice element when is_char element ->
        [ "a C string is written `c\"...\"`" ]
    | Slice _ -> [ "a pointer to the elements is `.ptr`" ]
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
    | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
    | Array _ | Error ->
        []
  in
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    ~notes
    "an argument for `...` must be a number, a `bool`, a pointer or a struct"

let assigned_const span (slot : Ty.slot) =
  let label =
    match slot.qualifiers.constness with
    | Const -> Format.asprintf "has type `%a`" Ty.pp_slot slot
    | Mutable -> Format.asprintf "`%a` has a `const` member" Ty.pp slot.ty
  in
  Diagnostic.error span ~label "what is `const` must not be assigned to"

let not_a_variable span =
  Diagnostic.error span ~label:"cannot be assigned to"
    "only a variable, a member, an element or what a pointer points to can be \
     assigned to"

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
  | Does_not_fit -> "does not fit in the type it is converted to"
  | No_enumerator -> "is the value of no enumerator"
  | Out_of_bounds -> "is out of bounds"
  | Outside range ->
      Format.asprintf "is not in the bit-field's range, %a" Integer.pp_range
        range
  | Null_pointer -> "is null"

let always_fails span undefined =
  Diagnostic.error span
    ~label:(undefined_label undefined)
    "a checked operation must not be certain to fail"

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
let length_not_constant = must_be_constant "the length of an array"
let case_not_constant = must_be_constant "the value of a `case`"
let enumerator_not_constant = must_be_constant "the value of an enumerator"
let width_not_constant = must_be_constant "the width of a bit-field"

let missing_cases span (ty : Ty.t) names =
  let text = names |> List.map (Format.asprintf "`%s`") in
  Diagnostic.error span
    ~label:(Format.asprintf "missing %s" (String.concat ", " text))
    ~notes:[ "`default:` is for all of the others" ]
    (match ty with
    | Enum_union _ ->
        "a `switch` on an enum union must have a case for each of its cases, \
         or a `default`"
    | _ ->
        "a `switch` on an enum must have a case for each enumerator, or a \
         `default`")

(* Enum unions *)

let case_not_named span ty =
  Diagnostic.error span ~label:"names no case"
    ~notes:[ "write which case it holds: `{ .name = ... }`" ]
    (Format.asprintf "a value of `%a` must be given by one of its cases" Ty.pp
       ty)

let several_cases span ty =
  Diagnostic.error span ~label:"a second value"
    (Format.asprintf "a value of `%a` must hold one case" Ty.pp ty)

let name_of_case ({ name; _ } : Typed.member) =
  match name with Some name -> name | None -> failwith "a case with no name"

let payload_of_void case span =
  let name = name_of_case case in
  Diagnostic.error span ~label:"a value"
    ~notes:[ Format.asprintf "write `.%s = {}`" name ]
    (Format.asprintf "the case `%s` is `void`, and must be given `{}`" name)

let no_case span name ty =
  Diagnostic.error span ~label:"no such case"
    (Format.asprintf "`%a` has no case `%s`" Ty.pp ty name)

let not_a_case_label span ty =
  Diagnostic.error span ~label:"not a case"
    ~notes:[ "the forms are `case .c:`, `case .c(x):` and `case .c(*x):`" ]
    (Format.asprintf "a label of a `switch` on `%a` must name one of its cases"
       Ty.pp ty)

let case_of_other span (ty : Ty.t) =
  let notes =
    match ty with
    | Enum _ -> [ "an enumerator is written without the dot: `case c:`" ]
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
    | Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
    | Slice _ | Error ->
        []
  in
  Diagnostic.error span
    ~label:(Format.asprintf "in a `switch` on `%a`" Ty.pp ty)
    ~notes "`case .c:` must be in a `switch` on an enum union"

let binds_nothing span case =
  Diagnostic.error span ~label:"nothing to bind"
    (Format.asprintf "the case `%s` is `void`, and holds nothing"
       (name_of_case case))

let shared_binding span =
  Diagnostic.error span ~label:"beside another label"
    "a label that binds what its case holds must be the only one of its body"

let pointer_into_value span =
  Diagnostic.error span ~label:"points into the operand"
    "the operand of the `switch` must be in a variable to bind a pointer into \
     it"

let fallthrough_into_binding span =
  Diagnostic.error span ~label:"goes to a case that binds what it holds"
    "`fallthrough;` must not lead to a case that binds"
