module Diagnostic = Source.Diagnostic

let plural = function 1 -> "" | _ -> "s"

(* Texts as a list in a sentence. *)
let listed texts =
  match List.rev texts with
  | [] -> ""
  | [ only ] -> only
  | [ last; first ] -> Format.asprintf "%s and %s" first last
  | last :: rest ->
      Format.asprintf "%s, and %s" (String.concat ", " (List.rev rest)) last

let expected_kind kind span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "expected %s, found `%a`" kind Ty.pp ty)
    "mismatched types"

let not_an_integer = expected_kind "an integer"
let null_label ty = Format.asprintf "`%a` may be null" Ty.pp ty

let written_as_c_string : Diagnostic.note =
  Help "write a C string as `c\"...\"`"

let use_nullptr : Diagnostic.note = Help "write the null pointer as `nullptr`"
let only_optional_is_null : Diagnostic.note = Note "only a `T*?` can be null"

let may_be_null : Diagnostic.note =
  Help "check it first, as in `if (p)`, or use `p!` if it is never null"

let written_as ty : Diagnostic.note =
  Help (Format.asprintf "write the conversion: `(%a)(...)`" Ty.pp ty)

let written_to_enum ty : Diagnostic.note =
  Help
    (Format.asprintf
       "use `#to_enum(%a, ...)`, which checks that an enumerator has the value"
       Ty.pp ty)

let through_integer underlying : Diagnostic.note =
  Help
    (Format.asprintf "convert it to an integer first: `(%a)(...)`" Integer.pp
       underlying)

(* Whether the types would convert if what is pointed to had no qualifiers. *)
let loses_qualifiers ~expected ~found =
  let of_slot (slot : Ty.slot) =
    Ty.mutable_ (Ty.drop_outer_restrict slot.ty) |> Ty.aligned slot.alignment
  in
  let without_qualifiers : Ty.t -> Ty.t = function
    | Pointer pointer -> Ty.pointer_to (of_slot (Ty.pointee pointer))
    | Slice slice -> Ty.slice_of (of_slot (Ty.element slice))
    | Array { element; _ } -> Ty.slice_of (of_slot (Ty.mutable_ element))
    | ty -> ty
  in
  let from = without_qualifiers found in
  Ty.agrees from expected || Ty.coerces ~from:(Ty.mutable_ from) ~into:expected

let rec pointee_qualifiers (slot : Ty.slot) =
  match slot.ty with
  | Pointer pointer -> Ty.qualifiers (Ty.pointee pointer)
  | Slice slice -> Ty.qualifiers (Ty.element slice)
  | Array _ -> Ty.qualifiers slot
  | Optional ty -> pointee_qualifiers (Ty.mutable_ ty)
  | Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Error ->
      Ty.unqualified

let lost_qualifiers ~expected ~found =
  let kept = pointee_qualifiers (Ty.mutable_ expected)
  and had = pointee_qualifiers found in
  [
    (had.access.constness = Const && kept.access.constness = Mutable, "const");
    ( had.access.volatility = Volatile && kept.access.volatility = Stable,
      "volatile" );
    (had.aliasing = Restrict && kept.aliasing = May_alias, "restrict");
  ]
  |> List.filter_map (fun (is_lost, name) ->
      if is_lost then Some name else None)

(* A character of a C string, which can be `const`. *)
let is_char : Ty.t -> bool = function
  | Integer (Plain_char _) -> true
  | _ -> false

let never_null : Diagnostic.note = Note "a `T*` is never null"

let compared_with_null : Diagnostic.note =
  Help "to ask whether it is null, compare it: `p != nullptr`"

type asked_by = Clam | C_header

let never_null_in_header : Diagnostic.note =
  Note "the C header says that this argument must not be null"

let conversion_note ~(expected : Ty.t) ~(found : Ty.slot) ~is_null_constant :
    Diagnostic.note list =
  match (expected, found.ty) with
  | (Integer _ | Floating _ | Bool), Enum _ -> [ written_as expected ]
  | Bool, Optional _ -> [ compared_with_null ]
  | Bool, Pointer _ -> [ never_null ]
  | Enum _, Integer _ -> [ written_to_enum expected ]
  | Pointer _, Integer _ when is_null_constant ->
      [ use_nullptr; only_optional_is_null ]
  | Optional _, Integer _ when is_null_constant -> [ use_nullptr ]
  | Pointer _, Optional _ -> [ may_be_null ]
  | ( (Pointer { pointee; _ } | Optional (Pointer { pointee; _ })),
      Slice { element; _ } )
    when is_char pointee && is_char element ->
      [ Note "a slice has no NUL after it"; written_as_c_string ]
  | (Pointer _ | Optional _ | Slice _), _
    when loses_qualifiers ~expected ~found:found.ty ->
      lost_qualifiers ~expected ~found
      |> List.map (fun qualifier ->
          Diagnostic.Note
            (Format.asprintf "a conversion cannot remove `%s`" qualifier))
  | Pointer _, Nullptr -> [ only_optional_is_null ]
  | Struct a, Struct b
    when Option.is_none (Ty.Body_id.name a)
         && Option.is_none (Ty.Body_id.name b) ->
      [ Note "each `struct { ... }` is a distinct type" ]
  | Union a, Union b
    when Option.is_none (Ty.Body_id.name a)
         && Option.is_none (Ty.Body_id.name b) ->
      [ Note "each `union { ... }` is a distinct type" ]
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ),
      _ ) ->
      []

let about_alignment ({ asked; promised; typedef } : Lost_alignment.t) :
    Diagnostic.note list =
  let multiple =
    match asked with
    | Bytes bytes -> Int.to_string bytes
    | Of_unread_struct -> "its own alignment"
  in
  let anywhere =
    match promised with
    | Bytes 1 -> "address"
    | Bytes bytes -> Format.asprintf "multiple of %d" bytes
    | Of_unread_struct -> "multiple of its own alignment, which is less"
  in
  let note =
    Format.asprintf
      "what it points to has to be at a multiple of %s, and this can be at any \
       %s"
      multiple anywhere
  in
  let help name = Format.asprintf "declare what it points to as a `%s`" name in
  Diagnostic.Note note
  :: (Option.to_list typedef
     |> List.map (fun name -> Diagnostic.Help (help name)))

(* Why a pointer that can't be null is asked for. *)
let asked_by_note asked_by ~(expected : Ty.t) ~(found : Ty.slot) :
    Diagnostic.note list =
  match (asked_by, expected, found.ty) with
  | C_header, Pointer _, (Optional _ | Nullptr) -> [ never_null_in_header ]
  | (Clam | C_header), _, _ -> []

let mismatch span ~asked_by ~expected ~found ~lost_alignment ~is_null_constant =
  let expected_text, found_text =
    Ty.distinguishing_texts (Ty.mutable_ expected) found
  in
  Diagnostic.error span
    ~label:
      (Format.asprintf "expected `%s`, found `%s`" expected_text found_text)
    ~notes:
      (asked_by_note asked_by ~expected ~found
      @
      match lost_alignment with
      | Some lost -> about_alignment lost
      | None -> conversion_note ~expected ~found ~is_null_constant)
    "mismatched types"

let operands_note ~(lhs : Ty.slot) ~(rhs : Ty.slot) ~has_null_constant :
    Diagnostic.note list =
  match (lhs.ty, rhs.ty) with
  | (Pointer _, Integer _ | Integer _, Pointer _) when has_null_constant ->
      [ use_nullptr; only_optional_is_null ]
  | (Optional _, Integer _ | Integer _, Optional _) when has_null_constant ->
      [ use_nullptr ]
  | Enum { underlying; _ }, Integer _ | Integer _, Enum { underlying; _ } ->
      [ through_integer underlying ]
  | Pointer _, Nullptr | Nullptr, Pointer _ -> [ never_null ]
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ),
      _ ) ->
      []

let operands_differ span ~operator ~lhs ~rhs ~has_null_constant =
  let lhs_text, rhs_text = Ty.distinguishing_texts lhs rhs in
  Diagnostic.error span ~label:"the operands have different types"
    ~notes:(operands_note ~lhs ~rhs ~has_null_constant)
    (Format.asprintf "cannot apply `%s` to `%s` and `%s`" operator lhs_text
       rhs_text)

let no_arithmetic span (ty : Ty.t) =
  let notes =
    match ty with
    | Enum { underlying; _ } -> [ through_integer underlying ]
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
    | Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
    | Slice _ | Error ->
        []
  in
  Diagnostic.error span ~label:"expected a number" ~notes
    (Format.asprintf "cannot do arithmetic on `%a`" Ty.pp ty)

let not_for_floating span ~operator ty =
  Diagnostic.error span ~label:"expected an integer"
    (Format.asprintf "cannot apply `%s` to `%a`" operator Ty.pp ty)

let not_comparable span ~operator ty =
  Diagnostic.error span ~label:"expected numbers, `bool`s, or pointers"
    (Format.asprintf "cannot apply `%s` to `%a`" operator Ty.pp ty)

let functions_in_order span ~operator =
  Diagnostic.error span ~label:"pointers to functions have no order"
    (Format.asprintf "cannot compare pointers to functions with `%s`" operator)

let not_a_condition = expected_kind "a number, a `bool`, or a pointer"

let not_switchable span ty =
  Diagnostic.error span
    ~label:"expected an integer, a `bool`, an enum, or an enum union"
    (Format.asprintf "cannot `switch` on a value of type `%a`" Ty.pp ty)

let type_as_value span =
  Diagnostic.error span ~label:"not a value" "expected a value, found a type"

let type_in_parens span =
  Diagnostic.error span ~label:"not a value"
    ~notes:[ Help "put the operand of a cast in parentheses, as in `(T)(-x)`" ]
    "expected a value, found a type"

let function_type_as_value span =
  Diagnostic.error span ~label:"not a value"
    ~notes:[ Help "use a pointer to the function, as in `(T*(U)*)x`" ]
    "cannot use a function type by value"

let cast_before_postfix span =
  Diagnostic.error span ~label:"in C the cast applies to what follows too"
    ~notes:
      [
        Help
          "add parentheses to say what is cast, as in `((T)(x)).y` or \
           `(T)((x).y)`";
      ]
    "ambiguous cast"

let cast_operands span =
  Diagnostic.error span ~label:"expected one value" "invalid operand of a cast"

(* Pointers and members *)

let not_a_pointer span ty =
  Diagnostic.error span ~label:"not a pointer"
    (Format.asprintf "type `%a` cannot be dereferenced" Ty.pp ty)

let no_elements_of_void span =
  Diagnostic.error span ~label:"has type `void*`"
    ~notes:[ Help "convert it to a `char*` first, to count in bytes" ]
    "cannot index or slice a `void*`"

let optional_pointer span ty =
  Diagnostic.error span ~label:(null_label ty) ~notes:[ may_be_null ]
    "cannot dereference a pointer that may be null"

let not_optional span ~operator ty =
  Diagnostic.error span ~label:"expected a pointer that may be null"
    (Format.asprintf "cannot apply `%s` to `%a`" operator Ty.pp ty)

let never_null = Diagnostic.warning ~label:"cannot be null here"

let unused_default span =
  never_null span "unnecessary `??`"
    ~notes:[ Help "remove the `??` and what follows it" ]

let unused_assertion span =
  never_null span "unnecessary `!`" ~notes:[ Help "remove the `!`" ]

let known_comparison span ~holds =
  never_null span (Format.asprintf "comparison is always %b" holds)

let like_a_power ~in_hexadecimal span =
  Diagnostic.warning span ~label:"this is the exclusive or of the bits"
    ~notes:
      [
        Help
          (Format.asprintf "if it is meant, write a number in hexadecimal: `%s`"
             in_hexadecimal);
      ]
    "exclusive or looks like a power"

let unset span name (ty : Ty.t) =
  let notes : Diagnostic.note list =
    match ty with
    | Union _ -> [ Help "assign to the union as a whole: `{ .member = ... }`" ]
    | Struct _ -> [ Help "assign to the struct as a whole, not to its members" ]
    | Array _ -> [ Help "assign to the array as a whole, not to its elements" ]
    | Enum_union _ | Slice _ | Integer _ | Floating _ | Bool | Void | Pointer _
    | Optional _ | Nullptr | Function _ | Enum _ | Abstract _ | Error ->
        []
  in
  Diagnostic.error span
    ~label:
      (Format.asprintf "`%s` used here but it is possibly uninitialized" name)
    ~notes
    (Format.asprintf "used variable `%s` is possibly uninitialized" name)

let no_initializer span =
  Diagnostic.error span ~label:"missing an initializer"
    "module-level variable without an initializer"

let no_address span =
  Diagnostic.error span ~label:"has no address"
    "cannot take the address of this expression"

let qualified_constexpr span qualifier =
  let qualifier =
    match qualifier with `Volatile -> "volatile" | `Restrict -> "restrict"
  in
  Diagnostic.error span
    ~label:(Format.asprintf "this is `%s`" qualifier)
    (Format.asprintf "a `constexpr` constant cannot be `%s`" qualifier)

let address_of_constexpr span =
  Diagnostic.not_implemented span
    "taking the address of a `constexpr` constant is"

let address_of_bits span =
  Diagnostic.error span ~label:"bit-fields have no address"
    "cannot take the address of a bit-field"

let address_of_unaligned span =
  Diagnostic.error span ~label:"may be unaligned, as it is in a packed C type"
    ~notes:[ Help "copy it to a variable, and point to that" ]
    "cannot take the address of a value that may be unaligned"

let no_members span (ty : Ty.t) =
  let notes : Diagnostic.note list =
    match ty with
    | Enum_union _ ->
        [ Help "read what an enum union holds with `switch`: `case .c(x):`" ]
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
    | Function _ | Enum _ | Struct _ | Union _ | Abstract _ | Array _ | Slice _
    | Error ->
        []
  in
  Diagnostic.error span ~label:"not a struct, a union, or a slice" ~notes
    (Format.asprintf "type `%a` has no members" Ty.pp ty)

let no_member span ~name ty =
  Diagnostic.error span ~label:"unknown member"
    (Format.asprintf "no member `%s` on type `%a`" name Ty.pp ty)

(* Arrays and slices *)

let not_indexable span ty =
  Diagnostic.error span ~label:"expected an array, a slice, or a pointer"
    (Format.asprintf "cannot index into a value of type `%a`" Ty.pp ty)

let not_sliceable span ty =
  Diagnostic.error span ~label:"expected an array or a slice"
    (Format.asprintf "cannot slice a value of type `%a`" Ty.pp ty)

let no_elements_of_function span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    "cannot index or slice a pointer to a function"

let slice_of_value span =
  Diagnostic.not_decided span
    ~notes:[ Help "assign the array to a variable first" ]
    "a slice of an array that is in no variable is"

let part_of_slice span =
  Diagnostic.not_decided span
    "changing or pointing to the `ptr` or the `len` of a slice is"

let no_slice_member span name =
  Diagnostic.error span ~label:"unknown member"
    ~notes:[ Note "the members of a slice are `ptr` and `len`" ]
    (Format.asprintf "no member `%s` on a slice" name)

let too_many_elements span ty =
  Diagnostic.error span ~label:"no element left for this value"
    (Format.asprintf "too many values for `%a`" Ty.pp ty)

(* Braced initializers *)

let braced_scalar span ty =
  Diagnostic.not_implemented span
    (Format.asprintf "a braced initializer for `%a` is" Ty.pp ty)

let braced_abstract span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "it is not known what is in a `%a`" Ty.pp ty)
    (Format.asprintf "cannot initialize a `%a` with braces" Ty.pp ty)

let braced_unknown span =
  Diagnostic.error span
    ~label:"cannot infer the type of this braced initializer"
    ~notes:[ Help "write the type before it: `(T){ ... }`" ]
    "type annotation needed"

let too_many_members span ty =
  Diagnostic.error span ~label:"no member left for this value"
    (Format.asprintf "too many values for `%a`" Ty.pp ty)

(* Why empty braces are not enough, or that they are. *)
let zero_note (without_zero : Ty.member option) : Diagnostic.note =
  match without_zero with
  | None -> Help "use `{}` to make every member zero"
  | Some { name = None; _ } -> failwith "an anonymous member with no zero"
  | Some { name = Some name; slot; _ } ->
      let why =
        match slot.ty with
        | Abstract _ -> "is not known to have a zero"
        | _ -> "has no zero"
      in
      Note
        (Format.asprintf
           "`{}` cannot make every member zero: `%s` has type `%a`, which %s"
           name Ty.pp_slot slot why)

type step = Member of string | Element of int

type missing =
  | Part of step list
  | Elements of { within : step list; first : int; last : int }
  | One_of of missing list

(* As it is written after a value, but with no dot at the start. *)
let pp_path ppf path =
  path
  |> List.iteri (fun index step ->
      match step with
      | Member name when index = 0 -> Format.pp_print_string ppf name
      | Member name -> Format.fprintf ppf ".%s" name
      | Element index -> Format.fprintf ppf "[%d]" index)

let rec pp_missing ppf = function
  | Part path -> Format.fprintf ppf "`%a`" pp_path path
  | Elements { within; first; last } when first = last ->
      Format.fprintf ppf "`%a[%d]`" pp_path within first
  | Elements { within; first; last } ->
      Format.fprintf ppf "`%a[%d]` to `%a[%d]`" pp_path within first pp_path
        within last
  | One_of members ->
      Format.fprintf ppf "one of (%a)"
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
           pp_missing)
        members

(* Every second element of a long array can be missing. *)
let most_listed = 5

let missing_label missing =
  let texts = List.map (Format.asprintf "%a" pp_missing) missing in
  let texts =
    if List.compare_length_with texts most_listed <= 0 then texts
    else List.filteri (fun index _ -> index < most_listed) texts @ [ "others" ]
  in
  Format.asprintf "missing %s" (listed texts)

let without_elements span ty ~label ~has_zero =
  let notes : Diagnostic.note list =
    if has_zero then [ Help "use `{}` to make every element zero" ] else []
  in
  Diagnostic.error span ~label ~notes
    (Format.asprintf "missing elements in initializer of `%a`" Ty.pp ty)

let too_few_elements span ty ~given ~length =
  without_elements span ty
    ~label:
      (Format.asprintf "expected %d value%s, found %d" length (plural length)
         given)

let missing_elements span ty missing =
  without_elements span ty ~label:(missing_label missing)

let no_designated_member span ty =
  Diagnostic.error span ~label:"not a struct or a union"
    (Format.asprintf "designator of a member in initializer of `%a`" Ty.pp ty)

let no_designated_element span ty =
  Diagnostic.error span ~label:"not an array"
    (Format.asprintf "designator of an element in initializer of `%a`" Ty.pp ty)

let index_out_of_bounds span ty =
  Diagnostic.error span ~label:"no such element"
    (Format.asprintf "index out of bounds of `%a`" Ty.pp ty)

let designator_inside span ty =
  Diagnostic.not_decided span
    (Format.asprintf "a designator for a part of a `%a` is" Ty.pp ty)

let missing_members span ty ~is_empty ~without_zero missing =
  let notes =
    match without_zero with
    | Some _ when not is_empty -> []
    | None | Some _ -> [ zero_note without_zero ]
  in
  Diagnostic.error span ~label:(missing_label missing) ~notes
    (Format.asprintf "missing member%s in initializer of `%a`"
       (match missing with [ Part _ ] | [ One_of _ ] -> "" | _ -> "s")
       Ty.pp ty)

let no_member_given span ~without_zero ty =
  Diagnostic.error span ~label:"expected one member"
    ~notes:[ zero_note without_zero ]
    (Format.asprintf "missing member in initializer of union `%a`" Ty.pp ty)

let several_members span ty =
  Diagnostic.error span ~label:"second value"
    (Format.asprintf "multiple members in initializer of union `%a`" Ty.pp ty)

let does_not_fit ty = Format.asprintf "constant does not fit in `%a`" Ty.pp ty

let convert_anyway ty : Diagnostic.note =
  Help (Format.asprintf "use `(%a)(...)` to convert it anyway" Ty.pp ty)

let would_become (becomes : Typed.constant) =
  match becomes with
  | Int_value { value; _ } ->
      Format.asprintf "would become `%a`" Z.pp_print value
  | Bool_value value -> Format.asprintf "would become `%b`" value
  | _ -> "too large"

let constant_does_not_fit span ~becomes ty =
  Diagnostic.error span ~label:(would_become becomes)
    ~notes:[ convert_anyway ty ]
    (does_not_fit ty)

let exactly_as_written : Diagnostic.note =
  Note "a `constexpr` constant has exactly the value that is written"

let constexpr_does_not_fit span ~becomes ty =
  Diagnostic.error span ~label:(would_become becomes)
    ~notes:[ exactly_as_written; convert_anyway ty ]
    (does_not_fit ty)

let constexpr_rounded span ~becomes ~literal ty =
  let help : Diagnostic.note =
    match literal with
    | Some literal ->
        Help (Format.asprintf "write a `%a` literal: `%s`" Ty.pp ty literal)
    | None -> convert_anyway ty
  in
  let label =
    if Constant.truth becomes then "would be rounded" else "would become zero"
  in
  Diagnostic.error span ~label
    ~notes:[ exactly_as_written; help ]
    (Format.asprintf "constant cannot be represented exactly in `%a`" Ty.pp ty)

type integer_help = Write_integer of string | Write_cast | No_integer

let constexpr_from_floating span ~help ~(expected : Ty.t) ~(found : Ty.t) =
  let help : Diagnostic.note list =
    match help with
    | Write_integer integer ->
        [ Help (Format.asprintf "write the integer: `%s`" integer) ]
    | Write_cast -> [ written_as expected ]
    | No_integer -> []
  in
  Diagnostic.error span
    ~label:
      (Format.asprintf "expected `%a`, found `%a`" Ty.pp expected Ty.pp found)
    ~notes:
      (Note
         (Format.asprintf
            "a `constexpr` constant of type `%a` needs the value of an integer"
            Ty.pp expected)
      :: help)
    "mismatched types"

let constant_has_no_value span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "cannot be converted to `%a`" Ty.pp ty)
    (does_not_fit ty)

let literal_too_large span ty =
  Diagnostic.error span ~label:"too large"
    (Format.asprintf "literal out of range for `%a`" Ty.pp ty)

let malformed_text span (error : Text.error) =
  let label, message =
    match error with
    | Unknown_escape escape ->
        ( "unknown escape sequence",
          Format.asprintf "unknown escape sequence `%s`" escape )
    | Too_large escape ->
        ( Format.asprintf "`%s` does not fit in a character of this literal"
            escape,
          "numeric escape out of range" )
    | Not_a_character escape ->
        ( Format.asprintf "`%s` is not a Unicode character" escape,
          "invalid Unicode escape" )
    | Not_utf8 -> ("invalid UTF-8", "literal is not valid UTF-8")
    | Several_characters ->
        ("more than one character", "character constant has several characters")
    | Several_units character ->
        ( Format.asprintf "`%s` does not fit in one unit of this constant"
            character,
          "character too large for its constant" )
  in
  Diagnostic.error span ~label message

let integer_too_large span =
  Diagnostic.error span ~label:"does not fit in any integer type"
    ~notes:[ Note "a decimal literal is signed unless it ends in `u`" ]
    "integer literal is too large"

(* Conversions *)

let conversion_arguments span macro =
  Diagnostic.error span ~label:"expected a type and a value"
    ~notes:[ Help (Format.asprintf "write `%s(T, x)`" macro) ]
    (Format.asprintf "invalid arguments to `%s`" macro)

let no_conversion span ~(from : Ty.slot) ~(into : Ty.t) =
  let notes =
    match (from.ty, into) with
    | (Integer _ | Floating _ | Bool), Enum _ -> [ written_to_enum into ]
    | _ -> []
  in
  let from, into = Ty.distinguishing_texts from (Ty.mutable_ into) in
  Diagnostic.error span ~label:"invalid cast" ~notes
    (Format.asprintf "casting `%s` to `%s` is invalid" from into)

let null_cast_away span ~label ~help ~from ~into =
  let from, into =
    Ty.distinguishing_texts (Ty.mutable_ from) (Ty.mutable_ into)
  in
  Diagnostic.error span ~label ~notes:[ Help help ]
    (Format.asprintf "casting `%s` to `%s` skips a null check" from into)

let casts_away_inner_null =
  null_cast_away ~label:"the pointer behind this one may be null"
    ~help:"keep the `?` of the pointer behind this one"

let casts_away_null span ~(from : Ty.t) ~into =
  let checked =
    Format.asprintf "cast to `%a?` and check the result" Ty.pp into
  in
  let help =
    match from with
    | Optional _ ->
        Format.asprintf "%s, or use `p!` if it is never null" checked
    | _ -> checked
  in
  null_cast_away span ~label:"may be null" ~help ~from ~into

let cast_drops_restrict span ~(from : Ty.t) ~into ~position =
  let from, into =
    Ty.distinguishing_texts (Ty.mutable_ from) (Ty.mutable_ into)
  in
  Diagnostic.warning span
    ~label:"a call through the result need not keep the promise"
    (Format.asprintf "casting `%s` to `%s` drops `restrict` from parameter %d"
       from into position)

let not_to_enum span ty =
  Diagnostic.error span ~label:"not an enum"
    (Format.asprintf "`#to_enum` cannot convert to `%a`" Ty.pp ty)

let not_from_integer span ~from =
  Diagnostic.error span ~label:"not an integer"
    (Format.asprintf "`#to_enum` cannot convert from `%a`" Ty.pp from)

let no_such_enumerator span ty =
  Diagnostic.error span ~label:"not the value of an enumerator"
    (Format.asprintf "no enumerator of `%a` has this value" Ty.pp ty)

let not_a_value span =
  Diagnostic.error span ~label:"has type `void`"
    "cannot use a value of type `void`"

let not_a_function span ty =
  Diagnostic.error span ~label:"not a function"
    (Format.asprintf "expected a function, found `%a`" Ty.pp ty)

let optional_function span ty =
  Diagnostic.error span ~label:(null_label ty) ~notes:[ may_be_null ]
    "cannot call a pointer that may be null"

let argument_count span ~(signature : Ty.signature) ~found =
  let expected = Iarray.length signature.params in
  Diagnostic.error span
    ~label:(Format.asprintf "expected %d, found %d" expected found)
    ~notes:
      [
        Note
          (Format.asprintf "the function has type `%a`" Ty.pp_signature
             signature);
      ]
    (Format.asprintf
       "this function takes %s%d argument%s but %d argument%s supplied"
       (if signature.is_variadic then "at least " else "")
       expected (plural expected) found
       (match found with 1 -> " was" | _ -> "s were"))

let not_for_c span (ty : Ty.t) =
  let notes : Diagnostic.note list =
    match ty with
    | Slice { element; _ } when is_char element -> [ written_as_c_string ]
    | Slice _ -> [ Help "use `.ptr` for a pointer to the elements" ]
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
    | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
    | Array _ | Error ->
        []
  in
  Diagnostic.error span
    ~label:"expected a number, a `bool`, a pointer, or a struct" ~notes
    (Format.asprintf "cannot pass `%a` to a variadic function" Ty.pp ty)

let assigned_const span (slot : Ty.slot) =
  let label =
    match slot.access.constness with
    | Const -> Format.asprintf "has type `%a`" Ty.pp_slot slot
    | Mutable -> Format.asprintf "`%a` has a `const` member" Ty.pp slot.ty
  in
  Diagnostic.error span ~label "cannot assign to a `const` value"

let not_a_variable span =
  Diagnostic.error span ~label:"not assignable"
    "cannot assign to this expression"

let return_without_value span result =
  Diagnostic.error span ~label:"missing a value"
    (Format.asprintf "`return;` in a function that returns `%a`" Ty.pp result)

let return_with_value span =
  Diagnostic.error span ~label:"unexpected value"
    "`return` with a value in a function that returns `void`"

let end_without_return span result =
  Diagnostic.error span ~label:"the end of the function can be reached"
    (Format.asprintf "missing `return` in a function that returns `%a`" Ty.pp
       result)

let undefined_label : Constant.undefined -> string = function
  | Overflow -> "this overflows"
  | Division_by_zero -> "this divides by zero"
  | Not_a_number -> "this gives a NaN"
  | Shift_count -> "this shifts by a count out of range"
  | Shift_of_negative -> "this shifts a negative number left"
  | Does_not_fit -> "this does not fit in the type it is converted to"
  | No_enumerator -> "this is not the value of an enumerator"
  | Out_of_bounds -> "this is out of bounds"
  | Outside range ->
      Format.asprintf "this is not in the bit-field's range, %a"
        Integer.pp_range range
  | Null_pointer -> "this is null"

let always_fails span undefined =
  Diagnostic.error span
    ~label:(undefined_label undefined)
    "this operation will fail at run time"

let inferred_without_initializer span =
  Diagnostic.error span ~label:"cannot infer its type"
    "`auto` variable without an initializer"

let inferred_several span =
  Diagnostic.error span ~label:"second variable"
    "`auto` cannot declare more than one variable"

let nothing_to_leave span =
  Diagnostic.error span ~label:"nothing to `break` out of"
    "`break` outside of a loop or a `switch`"

let nothing_to_continue span =
  Diagnostic.error span ~label:"no loop to `continue`"
    "`continue` outside of a loop"

let no_such_label span name =
  Diagnostic.error span ~label:"no loop or `switch` around this has this label"
    (Format.asprintf "cannot find an enclosing label `%s`" name)

let leaves_deferred jump span =
  Diagnostic.error span ~label:"cannot leave a deferred statement"
    (Format.asprintf "`%s` out of a deferred statement" jump)

type body = If_without_else | Other_body

let defer_alone body span =
  let notes : Diagnostic.note list =
    match body with
    | If_without_else ->
        [
          Help
            "to test the condition when the enclosing block is left, write \
             `defer if (...) ...`";
        ]
    | Other_body -> []
  in
  Diagnostic.warning span ~label:"runs at once"
    ~notes:
      (Diagnostic.Note
         "the body of an `if` or a loop is a block, even without braces"
       :: notes
      @ [ Help "if this is intended, put braces around the `defer`" ])
    "`defer` is the only statement in its block"

let continue_of_switch span name =
  Diagnostic.error span
    ~label:(Format.asprintf "`%s` labels a `switch`, not a loop" name)
    "`continue` to a labeled `switch`"

let label_twice span name ~earlier =
  Diagnostic.redeclared ~what:"label" name span ~earlier

let falls_through span =
  Diagnostic.warning span ~label:"reached from the previous case"
    ~notes:
      [
        Help
          "end the previous case with `break;`, or with `[[fallthrough]];` if \
           this is intended";
      ]
    "implicit fallthrough into a `switch` case"

let case_twice span ~earlier =
  Diagnostic.error span ~label:"value already used"
    ~related:[ (earlier, "first used here") ]
    "duplicate `case` value"

let default_twice span ~earlier =
  Diagnostic.error span ~label:"second `default`"
    ~related:[ (earlier, "first `default` here") ]
    "multiple `default` labels in one `switch`"

type stop = { message : string; label : string; notes : Diagnostic.note list }

(* What [problem] is at its statement, where [failed] says that the evaluation
   failed. *)
let stop ~failed (problem : Core_eval.problem) =
  let because label = { message = failed; label; notes = [] } in
  match problem with
  | Undefined undefined -> because (undefined_label undefined)
  | Freed -> because "this uses a pointer to a variable that no longer exists"
  | Reinterpreted -> because "this sees a value as one of another type"
  | Called_as_another_type ->
      because "this calls a function as one of another type"
  | Inactive_member -> because "this uses a member that is not the one set"
  | Volatile -> because "this reads or writes a `volatile` place"
  | Writes_text -> because "this writes to a string literal"
  | Writes_const -> because "this writes to a `const` object"
  | Not_constant -> because "this is only known when the program runs"
  | Compares_functions ->
      {
        message =
          "cannot compare pointers to functions in a constant expression";
        label = "this compares pointers to functions";
        notes =
          [
            Note
              "two names may be one function, which is known only when the \
               program is linked";
          ];
      }

(* The call is another place only if [at] is in a function that it led to. *)
let in_call ~at ~call =
  if Source.Span.compare at call = 0 then [] else [ (call, "in this call") ]

let stopped_at ~failed ~at ~call problem =
  let { message; label; notes } = stop ~failed problem in
  Diagnostic.error at ~label ~related:(in_call ~at ~call) ~notes message

(* A span is in the file of its diagnostic, so the place in the other file is in
   a note. *)
let stopped_in_another_file ~failed ~at ~call ~called
    ({ function_; file; position = { line; column } } : Constant.place_in_file)
    problem =
  let { message; label; notes } = stop ~failed problem in
  let place =
    Format.asprintf "in `%s`, at %s:%d:%d: %s" function_ (Path.to_string file)
      line column label
  in
  Diagnostic.error at
    ~label:(Format.asprintf "the call of `%s` stops" called)
    ~related:(in_call ~at ~call)
    ~notes:(Diagnostic.Note place :: notes)
    message

let not_constexpr_call span name =
  Diagnostic.error span
    ~label:(Format.asprintf "`%s` is not `constexpr`" name)
    ~notes:[ Note "only a `constexpr` function can run at compile time" ]
    (Format.asprintf
       "cannot call non-`constexpr` function `%s` in a constant expression" name)

let only_called span ~name ~type_in_c =
  Diagnostic.not_implemented span
    (Format.asprintf "`%s` as a value, with the C type `%s`, is" name type_in_c)

let call_failed what call (failure : Constant.call_failure) =
  let failed = Format.asprintf "evaluation of %s failed" what in
  match failure with
  | Not_constexpr name -> not_constexpr_call call name
  | Being_checked symbol ->
      let name = Symbol.name symbol in
      Diagnostic.error call
        ~label:(Format.asprintf "the body of `%s` needs this value" name)
        (Format.asprintf "cycle detected when checking `%s`" name)
  | Stopped_at { problem; at } -> stopped_at ~failed ~at ~call problem
  | Stopped_in_another_file { problem; at; called; inside } ->
      stopped_in_another_file ~failed ~at ~call ~called inside problem
  | Too_many_steps limit ->
      Diagnostic.error call
        ~label:(Format.asprintf "it takes more than %d steps" limit)
        ~notes:[ Help "raise the limit with `-fconstexpr-steps=N`" ]
        failed
  | Too_deep limit ->
      Diagnostic.error call
        ~label:(Format.asprintf "it nests more than %d calls" limit)
        ~notes:[ Help "raise the limit with `-fconstexpr-depth=N`" ]
        failed
  | Stack_full nested ->
      Diagnostic.error call
        ~label:(Format.asprintf "it nests %d calls" nested)
        ~notes:
          [ Note "the stack of the compiler is full before the limit on calls" ]
        failed
  | Points_into_evaluation ->
      Diagnostic.error call ~label:"the result points to a local of the call"
        "a constant cannot point to memory of its evaluation"
  | Not_constant_result ->
      Diagnostic.error call
        ~label:"the result is only known when the program runs" failed
  | C_function_result ->
      Diagnostic.not_implemented call
        "a function of C as the result of a `constexpr` function in a constant \
         is"
  | Variable_argument ->
      Diagnostic.not_implemented call
        "passing a pointer to a variable of the module to a `constexpr` \
         function is"
  | Slice_argument ->
      Diagnostic.not_implemented call
        "passing a slice that is not of a string literal to a `constexpr` \
         function in a constant is"

let non_constexpr_in_constexpr span name =
  Diagnostic.error span ~label:"not `constexpr`"
    (Format.asprintf
       "cannot call non-`constexpr` function `%s` in a `constexpr` function"
       name)

let given_by_module_type_not_known span =
  Diagnostic.not_implemented span
    "using a function of a module that has a module type as a value, in a call \
     that a type or a `constexpr` constant needs, is"

let variable_in_constexpr span =
  Diagnostic.error span ~label:"a variable of a module"
    "`constexpr` functions cannot refer to the variables of a module"

let non_constant_value what span =
  Diagnostic.error span ~label:"non-constant value"
    (Format.asprintf "attempt to use a non-constant value in %s" what)

let no_value what span undefined =
  Diagnostic.error span
    ~label:(undefined_label undefined)
    (Format.asprintf "evaluation of %s failed" what)

let named_as_constexpr ty : Diagnostic.note =
  Help
    (Format.asprintf
       "declare a `constexpr %a` with this value, and use the constant here"
       Ty.pp ty)

let forbidden_operand what ({ at; operand } : Constant.forbidden) =
  match operand with
  | Not_a_constant -> non_constant_value what at
  | Does_not_fit -> no_value what at Does_not_fit
  | Not_constexpr name -> not_constexpr_call at name
  | Floating_operand { whole } ->
      Diagnostic.error at ~label:"floating operand"
        ~notes:
          [
            Note
              "only a literal can be floating there, and only as the operand \
               of a cast to an integer type, as in `(int)2.5`";
            named_as_constexpr whole;
          ]
        (Format.asprintf "cannot use a floating operand in %s" what)

let must_be_constant what span (error : Constant.error) =
  match error with
  | Not_constant -> Some (non_constant_value what span)
  | Forbidden forbidden -> Some (forbidden_operand what forbidden)
  | Undefined undefined -> Some (no_value what span undefined)
  | Call_failed { call; failure } -> Some (call_failed what call failure)
  | Already_reported -> None

let initializer_not_constant =
  must_be_constant "the initializer of a module-level variable"

let constant_not_constant = must_be_constant "a constant"
let length_not_constant = must_be_constant "the length of an array"
let case_not_constant = must_be_constant "a `case` label"
let enumerator_not_constant = must_be_constant "an enumerator"
let width_not_constant = must_be_constant "the width of a bit-field"
let index_not_constant = must_be_constant "the index of a designator"

let missing_cases span (ty : Ty.t) names =
  let missing = names |> List.map (Format.asprintf "`%s`") |> listed in
  Diagnostic.error span
    ~label:(Format.asprintf "%s not covered" missing)
    ~notes:
      [
        Note (Format.asprintf "the operand has type `%a`" Ty.pp ty);
        Help "add the missing cases, or a `default` for all of the others";
      ]
    (Format.asprintf "non-exhaustive `switch`: %s not covered" missing)

(* Enum unions *)

let case_not_named span ty =
  Diagnostic.error span ~label:"missing the name of a case"
    ~notes:[ Help "name the case that it holds: `{ .name = ... }`" ]
    (Format.asprintf "initializer of enum union `%a` does not name a case" Ty.pp
       ty)

let several_cases span ty =
  Diagnostic.error span ~label:"second value"
    (Format.asprintf "initializer of enum union `%a` gives more than one case"
       Ty.pp ty)

let name_of_case ({ name; _ } : Typed.member) =
  match name with Some name -> name | None -> failwith "a case with no name"

let payload_of_void case span =
  let name = name_of_case case in
  Diagnostic.error span ~label:"expected `{}`"
    ~notes:[ Help (Format.asprintf "write `.%s = {}`" name) ]
    (Format.asprintf "unexpected value for the `void` case `%s`" name)

let no_case span name ty =
  Diagnostic.error span ~label:"unknown case"
    (Format.asprintf "no case `%s` on type `%a`" name Ty.pp ty)

let not_a_case_label span ty =
  Diagnostic.error span ~label:"not a case"
    ~notes:[ Help "write `case .c:`, `case .c(x):`, or `case .c(*x):`" ]
    (Format.asprintf "expected a case of `%a`" Ty.pp ty)

let case_of_other span (ty : Ty.t) =
  let notes : Diagnostic.note list =
    match ty with
    | Enum _ -> [ Help "write an enumerator without the dot: `case c:`" ]
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
    | Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
    | Slice _ | Error ->
        []
  in
  Diagnostic.error span
    ~label:(Format.asprintf "`%a` is not an enum union" Ty.pp ty)
    ~notes "case of an enum union in a `switch` on another type"

let binds_nothing span case =
  Diagnostic.error span ~label:"nothing to bind"
    (Format.asprintf "cannot bind the value of the `void` case `%s`"
       (name_of_case case))

let shared_binding span =
  Diagnostic.error span ~label:"shares its body with another label"
    "cannot bind a value in a case with multiple labels"

let pointer_into_value span =
  Diagnostic.error span ~label:"points into the operand of the `switch`"
    ~notes:[ Help "assign the operand to a variable first" ]
    "cannot bind a pointer into a value that is in no variable"

let falls_into_binding span =
  Diagnostic.error span ~label:"reached from the previous case"
    ~notes:[ Help "end the previous case with `break;`" ]
    "cannot fall through to a case that binds a value"
