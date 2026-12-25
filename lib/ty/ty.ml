module Body_id = Symbol.Body_id

type constness = Mutable | Const
type volatility = Stable | Volatile
type qualifiers = { constness : constness; volatility : volatility }

let unqualified = { constness = Mutable; volatility = Stable }

type t =
  | Integer of Integer.t
  | Floating of Floating.t
  | Bool
  | Void
  | Pointer of slot
  | Optional of t
  | Nullptr
  | Struct of Body_id.t
  | Union of Body_id.t
  | Enum_union of Body_id.t
  | Abstract of Symbol.t
  | Array of { element : slot; length : int }
  | Slice of slot
  | Function of signature
  | Enum of enum
  | Error

and slot = { ty : t; qualifiers : qualifiers }
and signature = { params : t list; result : t; is_variadic : bool }
and enum = { id : Body_id.t; underlying : Integer.t; in_bits : Integer.t }

type bits = { width : int; laid_out_as : t }

type field = {
  name : string option;
  slot : slot;
  bits : bits option;
  is_unaligned : bool;
}

let is_padding { name; bits; _ } = Option.is_none name && Option.is_some bits

type members = { fields : field list; packing : int option }

type body =
  | Members of members
  | Alternatives of members
  | Cases of { tag : Integer.t; cases : field list }

type structs = body Body_id.Map.t
type enumerator = { name : string; value : Z.t }
type enums = enumerator list Body_id.Map.t

let mutable_ ty = { ty; qualifiers = unqualified }

let both a b =
  let constness =
    match (a.constness, b.constness) with
    | Const, _ | _, Const -> Const
    | Mutable, Mutable -> Mutable
  in
  let volatility =
    match (a.volatility, b.volatility) with
    | Volatile, _ | _, Volatile -> Volatile
    | Stable, Stable -> Stable
  in
  { constness; volatility }

(* As in C, an array is `const` or `volatile` when its elements are. *)
let rec qualify added { ty; qualifiers } =
  let ty =
    match ty with
    | Array { element; length } ->
        Array { element = qualify added element; length }
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
    | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
    | Slice _ | Error ->
        ty
  in
  { ty; qualifiers = both added qualifiers }

let array element length =
  { ty = Array { element; length }; qualifiers = element.qualifiers }

let rec copied = function
  | Array { element; length } ->
      Array { element = mutable_ (copied element.ty); length }
  | ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
    | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
    | Slice _ | Error ) as ty ->
      ty

let rec define definition = function
  | { ty = Abstract symbol; qualifiers } ->
      qualify qualifiers (definition symbol)
  | { ty; qualifiers } ->
      let ty =
        match ty with
        | Pointer slot -> Pointer (define definition slot)
        | Slice slot -> Slice (define definition slot)
        | Array { element; length } ->
            Array { element = define definition element; length }
        | Optional ty -> Optional (define definition (mutable_ ty)).ty
        | Function signature -> Function (define_signature definition signature)
        | ( Integer _ | Floating _ | Bool | Void | Nullptr | Enum _ | Struct _
          | Union _ | Enum_union _ | Abstract _ | Error ) as ty ->
            ty
      in
      { ty; qualifiers }

and define_signature definition { params; result; is_variadic } =
  let passed ty = copied (define definition (mutable_ ty)).ty in
  { params = List.map passed params; result = passed result; is_variadic }

let rec is_error = function
  | Error -> true
  | Array { element; _ } -> is_error element.ty
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Slice _ ->
      false

let has_unknown_params { params; _ } = List.exists is_error params

let rec agrees a b =
  match (a, b) with
  | Error, _ | _, Error -> true
  | Integer a, Integer b -> Integer.equal a b
  | Floating a, Floating b -> Floating.equal a b
  | Bool, Bool | Void, Void | Nullptr, Nullptr -> true
  | Optional a, Optional b -> agrees a b
  | Pointer a, Pointer b | Slice a, Slice b -> slots_agree a b
  | Struct a, Struct b | Union a, Union b | Enum_union a, Enum_union b ->
      Body_id.equal a b
  | Abstract a, Abstract b -> Symbol.equal a b
  | Array a, Array b -> a.length = b.length && slots_agree a.element b.element
  | Function a, Function b -> signatures_agree a b
  | Enum a, Enum b -> Body_id.equal a.id b.id
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ ),
      _ ) ->
      false

and slots_agree a b =
  match (a.ty, b.ty) with
  | Error, _ | _, Error -> true
  | _ -> a.qualifiers = b.qualifiers && agrees a.ty b.ty

and signatures_agree a b =
  has_unknown_params a || has_unknown_params b
  || List.compare_lengths a.params b.params = 0
     && a.is_variadic = b.is_variadic
     && List.for_all2 agrees a.params b.params
     && agrees a.result b.result

(* Whether what is pointed to can be seen as [into]: a qualifier can be added,
   and not deeper than this, as in C. *)
let sees ~from ~into =
  both from.qualifiers into.qualifiers = into.qualifiers
  && agrees (copied from.ty) (copied into.ty)

(* As `void*`, which can point to anything but a function. *)
let sees_untyped ~from ~into =
  match from.ty with
  | Function _ -> false
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _
  | Error ->
      sees ~from:{ from with ty = Void } ~into

let rec coerces ~from ~into =
  match (from, into) with
  | Pointer from, Pointer into ->
      (not (slots_agree from into))
      && (sees ~from ~into || sees_untyped ~from ~into)
  | Slice from, Slice into -> (not (slots_agree from into)) && sees ~from ~into
  | Array { element; _ }, Slice into -> sees ~from:element ~into
  | Array _, Array _ ->
      (not (agrees from into)) && agrees (copied from) (copied into)
  | Nullptr, Optional (Pointer _) -> true
  | Optional from, Optional into -> coerces ~from ~into
  | _, Optional inner ->
      (not (agrees from into))
      && (agrees from inner || coerces ~from ~into:inner)
  | ( _,
      ( Integer _ | Floating _ | Bool | Void | Pointer _ | Nullptr | Function _
      | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
      | Slice _ | Error ) ) ->
      false

let is_arithmetic = function
  | Integer _ | Floating _ | Bool -> true
  | Void | Pointer _ | Optional _ | Nullptr | Function _ | Enum _ | Struct _
  | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ | Error ->
      false

let promoted = function
  | Integer ty -> Integer (Integer.promoted ty)
  | Bool -> Integer Integer.int
  | ( Floating _ | Void | Pointer _ | Optional _ | Nullptr | Function _ | Enum _
    | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ | Error
      ) as ty ->
      ty

let common a b =
  match (a, b) with
  | Floating a, Floating b -> Floating (Floating.wider a b)
  | (Floating _ as ty), _ | _, (Floating _ as ty) -> ty
  | Integer a, Integer b -> Integer (Integer.wider a b)
  | _ -> failwith "the common type of what is not a number"

let rec forgets_null ~from ~into =
  match (from, into) with
  | Optional _, Pointer _ -> true
  | Optional from, Optional into -> forgets_null ~from ~into
  | (Pointer _ as from), Optional into -> forgets_null ~from ~into
  | Pointer from, Pointer into
  | Slice from, Slice into
  | Array { element = from; _ }, Array { element = into; _ } ->
      forgets_null ~from:from.ty ~into:into.ty
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ),
      _ ) ->
      false

let points_to_function = function
  | Pointer { ty = Function _; _ } | Optional (Pointer { ty = Function _; _ })
    ->
      true
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Slice _ | Error ->
      false

let abstract = function
  | Abstract symbol -> Some symbol
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Array _ | Slice _
  | Error ->
      None

let reconcile a b = if agrees a b then a else Error
let reconcile_slots a b = if slots_agree a b then a else mutable_ Error

let map_fields f = function
  | Members members ->
      Members { members with fields = List.map f members.fields }
  | Alternatives members ->
      Alternatives { members with fields = List.map f members.fields }
  | Cases { tag; cases } -> Cases { tag; cases = List.map f cases }

let fields_of = function
  | Members { fields; _ }
  | Alternatives { fields; _ }
  | Cases { cases = fields; _ } ->
      fields

let fields structs id =
  match Body_id.Map.find_opt id structs with
  | Some body -> fields_of body
  | None -> failwith "the members of a struct whose body is not known"

let rec has_any_alignment = function
  | Bool -> true
  | Integer integer -> Integer.width integer = 8
  | Array { element; _ } -> has_any_alignment element.ty
  | Floating _ | Void | Pointer _ | Optional _ | Nullptr | Function _ | Enum _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Slice _ | Error ->
      false

(* The structs, unions and enum unions that a value has in it, each once. A
   struct in a pointer or a slice is not. One that is still being defined has no
   body yet. *)
let held_by_value structs ty =
  let rec add held = function
    | (Struct id | Union id | Enum_union id) when Body_id.Set.mem id held ->
        held
    | Struct id | Union id | Enum_union id ->
        Body_id.Map.find_opt id structs
        |> Option.fold ~none:[] ~some:fields_of
        |> List.fold ~init:(Body_id.Set.add id held) (fun held field ->
            add held field.slot.ty)
    | Optional ty | Array { element = { ty; _ }; _ } -> add held ty
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Slice _ | Nullptr
    | Function _ | Enum _ | Abstract _ | Error ->
        held
  in
  add Body_id.Set.empty ty

let holds_by_value structs target ty =
  held_by_value structs ty |> Body_id.Set.mem target

let passed_in structs ty =
  let rec add (seen, passed) ty =
    match ty with
    | Pointer { ty; _ } | Slice { ty; _ } | Array { element = { ty; _ }; _ } ->
        add (seen, passed) ty
    | Optional ty -> add (seen, passed) ty
    | Function { params; result; _ } ->
        let by_value = result :: params in
        List.fold ~init:(seen, List.rev_append by_value passed) add by_value
    | (Struct id | Union id | Enum_union id)
      when not
             (Body_id.Set.mem id seen
             || Symbol.Module_id.equal (Body_id.module_ id) Symbol.Module_id.c)
      ->
        fields structs id
        |> List.map (fun { slot; _ } -> slot.ty)
        |> List.fold ~init:(Body_id.Set.add id seen, passed) add
    | Struct _ | Union _ | Enum_union _ | Integer _ | Floating _ | Bool | Void
    | Nullptr | Enum _ | Abstract _ | Error ->
        (seen, passed)
  in
  let _, passed = add (Body_id.Set.empty, []) ty in
  List.rev passed

(* [holds] is asked of the value, and of each member of what it has in it. *)
let for_all_parts structs slot ~holds =
  holds slot
  && held_by_value structs slot.ty
     |> Body_id.Set.for_all (fun id ->
         fields structs id |> List.for_all (fun field -> holds field.slot))

let is_assignable structs slot =
  let rec holds { ty; qualifiers } =
    match (qualifiers.constness, ty) with
    | Const, _ -> false
    | Mutable, Array { element; _ } -> holds element
    | ( Mutable,
        ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _
        | Nullptr | Function _ | Enum _ | Struct _ | Union _ | Enum_union _
        | Slice _ | Abstract _ | Error ) ) ->
        true
  in
  for_all_parts structs slot ~holds

type bracket = Fixed of int | Unknown_length

(* The brackets after an element, the outermost first, as they are written. *)
let rec bracketed slot =
  match slot with
  | { ty = Array { element; length }; _ } ->
      let brackets, element = bracketed element in
      (Fixed length :: brackets, element)
  | { ty = Slice element; qualifiers } when qualifiers = unqualified ->
      let brackets, element = bracketed element in
      (Unknown_length :: brackets, element)
  | {
   ty =
     ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
     | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
     | Slice _ | Error );
   _;
  } ->
      ([], slot)

let qualifiers_text { constness; volatility } =
  match (constness, volatility) with
  | Mutable, Stable -> None
  | Const, Stable -> Some "const"
  | Mutable, Volatile -> Some "volatile"
  | Const, Volatile -> Some "const volatile"

let pp_bracket ppf = function
  | Fixed length -> Format.fprintf ppf "[%d]" length
  | Unknown_length -> Format.pp_print_string ppf "[]"

type printers = {
  pp : Format.formatter -> t -> unit;
  pp_slot : Format.formatter -> slot -> unit;
  pp_signature : Format.formatter -> signature -> unit;
}

let pp_with pp_module =
  let pp_body ~unnamed ppf id =
    Format.fprintf ppf "%a%s" pp_module (Body_id.module_ id)
      (Body_id.name id |> Option.value ~default:unnamed)
  in
  let rec pp ppf = function
    | Integer ty -> Integer.pp ppf ty
    | Floating ty -> Floating.pp ppf ty
    | Bool -> Format.pp_print_string ppf "bool"
    | Void -> Format.pp_print_string ppf "void"
    | Pointer slot -> Format.fprintf ppf "%a*" pp_slot slot
    | Optional ty -> Format.fprintf ppf "%a?" pp ty
    | Nullptr -> Format.pp_print_string ppf "nullptr_t"
    | Struct id -> pp_body ~unnamed:"struct { ... }" ppf id
    | Union id -> pp_body ~unnamed:"union { ... }" ppf id
    | Enum_union id -> pp_body ~unnamed:"enum union { ... }" ppf id
    | Enum { id; _ } -> pp_body ~unnamed:"enum { ... }" ppf id
    | Abstract symbol ->
        Format.fprintf ppf "%a%s" pp_module (Symbol.module_ symbol)
          (Symbol.name symbol)
    | (Array _ | Slice _) as ty ->
        let brackets, element = bracketed (mutable_ ty) in
        pp_slot ppf element;
        List.iter (pp_bracket ppf) brackets
    | Function signature -> pp_signature ppf signature
    | Error -> Format.pp_print_string ppf "<error>"
  and pp_slot ppf { ty; qualifiers } =
    match (qualifiers_text qualifiers, ty) with
    | None, _ | Some _, (Array _ | Error) -> pp ppf ty
    | ( Some text,
        ( Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
        | Struct _ | Union _ | Enum_union _ | Abstract _ ) ) ->
        Format.fprintf ppf "%s %a" text pp ty
    | Some text, (Pointer _ | Optional _ | Slice _) ->
        Format.fprintf ppf "%a %s" pp ty text
  and pp_signature ppf { params; result; is_variadic } =
    let pp_sep ppf () = Format.pp_print_string ppf ", " in
    let rest =
      match (is_variadic, params) with
      | true, [] -> "..."
      | true, _ :: _ -> ", ..."
      | false, _ -> ""
    in
    Format.fprintf ppf "%a(%a%s)" pp result
      (Format.pp_print_list ~pp_sep pp)
      params rest
  in
  { pp; pp_slot; pp_signature }

let has_zero structs enums ty =
  let rec holds { ty; _ } =
    match ty with
    | Integer _ | Floating _ | Bool | Optional _ | Struct _ | Union _ | Error ->
        true
    | Array { element; _ } -> holds element
    | Enum { id; _ } ->
        Body_id.Map.find_opt id enums
        |> Option.exists
             (List.exists (fun { value; _ } -> Z.equal value Z.zero))
    | Void | Pointer _ | Nullptr | Function _ | Enum_union _ | Abstract _
    | Slice _ ->
        false
  in
  for_all_parts structs (mutable_ ty) ~holds

let rec field_without_zero structs enums id =
  fields structs id
  |> List.find_opt (fun { slot; _ } -> not (has_zero structs enums slot.ty))
  |> Option.map (fun field ->
      match field with
      | { name = None; slot = { ty = Struct inner | Union inner; _ }; _ } ->
          field_without_zero structs enums inner |> Option.value ~default:field
      | { name = Some _ | None; _ } -> field)

let { pp; pp_slot; pp_signature } = pp_with (fun _ _ -> ())

let { pp = pp_qualified; _ } =
  pp_with (fun ppf id -> Format.fprintf ppf "%s::" (Symbol.Module_id.name id))
