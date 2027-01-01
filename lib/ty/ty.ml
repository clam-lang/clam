module Body_id = Symbol.Body_id
include Qualifier

type t =
  | Integer of Integer.t
  | Floating of Floating.t
  | Bool
  | Void
  | Pointer of pointer
  | Optional of t
  | Nullptr
  | Struct of Body_id.t
  | Union of Body_id.t
  | Enum_union of Body_id.t
  | Abstract of Symbol.t
  | Array of { element : t; length : int }
  | Slice of slice
  | Function of signature
  | Enum of enum
  | Error

and pointer = {
  pointee : t;
  access : access;
  alignment : alignment;
  aliasing : aliasing;
}

and slice = { element : t; access : access; alignment : alignment }
and slot = { ty : t; access : access; alignment : alignment }
and signature = { params : t iarray; result : t; is_variadic : bool }
and enum = { id : Body_id.t; underlying : Integer.t; in_bits : Integer.t }

type bits = { width : int; laid_out_as : t }

type member = {
  name : string option;
  slot : slot;
  bits : bits option;
  is_unaligned : bool;
}

type members = { members : member iarray; layout : C_include.layout option }

type body =
  | Members of members
  | Alternatives of members
  | Cases of { tag : Integer.t; cases : member iarray }

type structs = body Body_id.Map.t
type enumerator = { name : string; value : Z.t }
type enums = enumerator list Body_id.Map.t

let mutable_ ty : slot = { ty; access = full_access; alignment = Own }
let aligned alignment (slot : slot) : slot = { slot with alignment }

let inside access (slot : slot) : slot =
  { slot with access = both_access access slot.access }

let pointee ({ pointee; access; alignment; aliasing = _ } : pointer) : slot =
  { ty = pointee; access; alignment }

let pointer_to ({ ty; access; alignment } : slot) =
  Pointer { pointee = ty; access; alignment; aliasing = May_alias }

let element ({ element; access; alignment } : slice) : slot =
  { ty = element; access; alignment }

let slice_of ({ ty; access; alignment } : slot) =
  Slice { element = ty; access; alignment }

let array (slot : slot) length : slot =
  { slot with ty = Array { element = slot.ty; length } }

(* [ty] with this aliasing on the pointer itself, or on each one in an array.
   With [Restrict], `int*` becomes `int* restrict` and `int*[2]` becomes
   `int* restrict[2]`. What the pointer points to is not changed. *)
let rec with_outer_aliasing aliasing = function
  | Pointer pointer -> Pointer { pointer with aliasing }
  | Optional ty -> Optional (with_outer_aliasing aliasing ty)
  | Array { element; length } ->
      Array { element = with_outer_aliasing aliasing element; length }
  | ( Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
    | Struct _ | Union _ | Enum_union _ | Abstract _ | Slice _ | Error ) as ty
    ->
      ty

let rec aliasing = function
  | Pointer { aliasing; _ } -> aliasing
  | Optional ty | Array { element = ty; _ } -> aliasing ty
  | Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Slice _ | Error ->
      May_alias

let drop_outer_restrict ty = with_outer_aliasing May_alias ty

let qualify ({ access; aliasing } : qualifiers) (slot : slot) =
  let ty =
    match aliasing with
    | Restrict -> with_outer_aliasing Restrict slot.ty
    | May_alias -> slot.ty
  in
  inside access { slot with ty }

let qualifiers ({ ty; access; alignment = _ } : slot) =
  { access; aliasing = aliasing ty }

type substitution = {
  whole : t -> slot option;
  abstract : Symbol.t -> slot;
  body : Body_id.t -> Body_id.t;
}

let by_parts _ = None

(* [instead] in the place of [slot], with what is said about either. The alignment
   is that of [slot] if it has one of its own. *)
let put_in (slot : slot) (instead : slot) =
  let alignment =
    match slot.alignment with
    | Own -> instead.alignment
    | Less _ | More _ -> slot.alignment
  in
  inside slot.access { instead with alignment }

(* Each arm keeps the access of the slot that it is given. Say [Key] is [int*]
   and the slot is the parameter `const Key* const key`:

     slot { access = const; ty = Pointer }      held: the const of the parameter
              |
              v
     slot { access = const; ty = Key }          the const of what it points to
              |
              v  the arm for [Abstract]
     slot { access = const; ty = int* }

   and the result is `int* const* const`. In that arm, [put_in] adds the access
   of the slot to the one that the definition of [Key] has itself.

   An element of an array has the access of the slot that the array is in, so
   the arm for [Array] goes on with [held element] and [array] takes the access
   back. *)
let rec substitute substitution (slot : slot) : slot =
  match substitution.whole slot.ty with
  | Some instead -> put_in slot instead
  | None -> substitute_parts substitution slot

and substitute_parts ({ whole = _; abstract; body } as substitution)
    (slot : slot) : slot =
  let held ty : slot = { slot with ty } in
  match slot.ty with
  | Abstract symbol -> put_in slot (abstract symbol)
  | Struct id -> held (Struct (body id))
  | Union id -> held (Union (body id))
  | Enum_union id -> held (Enum_union (body id))
  | Enum enum -> held (Enum { enum with id = body enum.id })
  | Array { element; length } ->
      array (substitute substitution (held element)) length
  | Pointer pointer ->
      let mapped = substitute substitution (pointee pointer) in
      held (pointer_to mapped |> with_outer_aliasing pointer.aliasing)
  | Slice slice -> held (slice_of (substitute substitution (element slice)))
  | Optional ty -> held (Optional (substitute substitution (mutable_ ty)).ty)
  | Function signature ->
      held (Function (substitute_signature substitution signature))
  | (Integer _ | Floating _ | Bool | Void | Nullptr | Error) as ty -> held ty

(* A `restrict` on a parameter itself is a part of the type of the function,
   and one on the result is not. *)
and substitute_signature substitution { params; result; is_variadic } =
  let substituted ty = (substitute substitution (mutable_ ty)).ty in
  {
    params = Iarray.map substituted params;
    result = drop_outer_restrict (substituted result);
    is_variadic;
  }

let body_id = function
  | Struct id | Union id | Enum_union id | Enum { id; _ } -> Some id
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Abstract _ | Array _ | Slice _ | Function _ | Error ->
      None

(* The types that a type is made of, one level down: `int*` for `int*[4]`. The
   members of a struct are not among them. *)
let direct_parts = function
  | Pointer { pointee = ty; _ }
  | Slice { element = ty; _ }
  | Array { element = ty; _ }
  | Optional ty ->
      [ ty ]
  | Function { params; result; is_variadic = _ } ->
      result :: Iarray.to_list params
  | Integer _ | Floating _ | Bool | Void | Nullptr | Enum _ | Struct _ | Union _
  | Enum_union _ | Abstract _ | Error ->
      []

let rec mentions_error ty =
  match ty with
  | Error -> true
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Slice _ ->
      List.exists mentions_error (direct_parts ty)

let rec find_body satisfies ty =
  match body_id ty with
  | Some id when satisfies id -> Some ty
  | Some _ | None -> List.find_map (find_body satisfies) (direct_parts ty)

let rec is_error = function
  | Error -> true
  | Array { element; _ } -> is_error element
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Slice _ ->
      false

let has_unknown_params { params; _ } = Iarray.exists is_error params

(* [is_abstract symbol ty] is whether the abstract type [symbol] is [ty]. *)
(* What an [Error] is the same type as. *)
type unknown = Agrees_with_all | Equals_itself

let agrees_if_unknown = function
  | Agrees_with_all -> true
  | Equals_itself -> false

let rec agrees_with ~same_body ~is_abstract ~unknown a b =
  let agrees_with = agrees_with ~same_body ~is_abstract ~unknown in
  let slots_agree_with = slots_agree_with ~same_body ~is_abstract ~unknown in
  match (a, b) with
  | Error, Error -> true
  | Error, _ | _, Error -> agrees_if_unknown unknown
  | Abstract symbol, ty | ty, Abstract symbol -> is_abstract symbol ty
  | Integer a, Integer b -> Integer.equal a b
  | Floating a, Floating b -> Floating.equal a b
  | Bool, Bool | Void, Void | Nullptr, Nullptr -> true
  | Optional a, Optional b -> agrees_with a b
  | Pointer a, Pointer b ->
      a.aliasing = b.aliasing && slots_agree_with (pointee a) (pointee b)
  | Slice a, Slice b -> slots_agree_with (element a) (element b)
  | Struct a, Struct b | Union a, Union b | Enum_union a, Enum_union b ->
      same_body a b
  | Array a, Array b -> a.length = b.length && agrees_with a.element b.element
  | Function a, Function b ->
      signatures_agree_with ~same_body ~is_abstract ~unknown a b
  | Enum a, Enum b ->
      Integer.equal a.underlying b.underlying && same_body a.id b.id
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Array _
      | Slice _ ),
      _ ) ->
      false

and slots_agree_with ~same_body ~is_abstract ~unknown (a : slot) (b : slot) =
  match (a.ty, b.ty) with
  | (Error, _ | _, Error) when agrees_if_unknown unknown -> true
  | _ ->
      a.access = b.access && a.alignment = b.alignment
      && agrees_with ~same_body ~is_abstract ~unknown a.ty b.ty

and signatures_agree_with ~same_body ~is_abstract ~unknown a b =
  (agrees_if_unknown unknown && (has_unknown_params a || has_unknown_params b))
  || a.is_variadic = b.is_variadic
     && Iarray.equal
          (agrees_with ~same_body ~is_abstract ~unknown)
          a.params b.params
     && agrees_with ~same_body ~is_abstract ~unknown a.result b.result

let is_same_abstract symbol = function
  | Abstract other -> Symbol.equal symbol other
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Array _ | Slice _
  | Error ->
      false

let equal_slots =
  slots_agree_with ~same_body:Body_id.equal ~is_abstract:is_same_abstract
    ~unknown:Equals_itself

let equal_signatures =
  signatures_agree_with ~same_body:Body_id.equal ~is_abstract:is_same_abstract
    ~unknown:Equals_itself

let agrees_with = agrees_with ~unknown:Agrees_with_all
let slots_agree_with = slots_agree_with ~unknown:Agrees_with_all
let signatures_agree_with = signatures_agree_with ~unknown:Agrees_with_all
let slots_can_agree = slots_agree_with ~is_abstract:(fun _ _ -> true)
let signatures_can_agree = signatures_agree_with ~is_abstract:(fun _ _ -> true)
let agrees_with = agrees_with ~is_abstract:is_same_abstract
let slots_agree_with = slots_agree_with ~is_abstract:is_same_abstract
let signatures_agree_with = signatures_agree_with ~is_abstract:is_same_abstract
let agrees = agrees_with ~same_body:Body_id.equal
let slots_agree = slots_agree_with ~same_body:Body_id.equal
let signatures_agree = signatures_agree_with ~same_body:Body_id.equal

(* A pointer that has `restrict` must still have it when it is seen through
   another pointer: `int* restrict*` is not an `int**`. It can be added. *)
let keeps_aliasing ~from ~into =
  match (aliasing from, aliasing into) with
  | Restrict, May_alias -> false
  | Restrict, Restrict | May_alias, (Restrict | May_alias) -> true

(* Whether a pointer to a function of type [from] converts to one of type
   [into]: they are the same but for a `restrict` on a parameter itself, which
   [into] can add and not drop.

     void*?(void*?, const void*?, size_t)                  from
     void*?(void*? restrict, const void*? restrict, size_t) into   yes

   A caller through [into] keeps a promise that the function does not need. The
   other way, a caller could break one that it needs. Only the parameters
   themselves can differ: a parameter that is a pointer to a function, or to a
   pointer, is compared exactly. *)
let signature_converts_with ~same_body ~(from : signature) ~(into : signature) =
  let agrees ~from ~into = agrees_with ~same_body into from in
  let param_converts from into =
    keeps_aliasing ~from ~into
    && agrees ~from:(drop_outer_restrict from) ~into:(drop_outer_restrict into)
  in
  has_unknown_params from || has_unknown_params into
  || from.is_variadic = into.is_variadic
     && Iarray.equal param_converts from.params into.params
     && agrees ~from:from.result ~into:into.result

let signature_converts = signature_converts_with ~same_body:Body_id.equal

(* The parameters of the function that a pointer of type [ty] points to. *)
let params_pointed_to = function
  | Pointer { pointee = Function { params; _ }; _ }
  | Optional (Pointer { pointee = Function { params; _ }; _ }) ->
      Some params
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Slice _ | Error ->
      None

let first_dropped_restrict ~from ~into =
  match (params_pointed_to from, params_pointed_to into) with
  | Some from, Some into ->
      let compared = Int.min (Iarray.length from) (Iarray.length into) in
      let rec first index =
        if index >= compared then None
        else if
          keeps_aliasing ~from:(Iarray.get from index)
            ~into:(Iarray.get into index)
        then first (index + 1)
        else Some (index + 1)
      in
      first 0
  | None, _ | _, None -> None

(* Whether what a pointer points to, of type [from], can be seen as an [into],
   leaving out its qualifiers, which [sees] compares. A function can gain a
   `restrict` on a parameter, and any other type must be the same. *)
let pointee_converts ~from ~into =
  match (from, into) with
  | Function from, Function into -> signature_converts ~from ~into
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ),
      _ ) ->
      agrees (drop_outer_restrict from) (drop_outer_restrict into)

(* Whether what is pointed to can be seen as [into]: a qualifier can be added,
   and not deeper than this, as in C.

     int*   as  const int*      from: int       into: const int      yes
     int**  as  int* const*     from: int*      into: int* const     yes
     int**  as  const int**     from: int*      into: const int*     no

   In the last line the two types themselves differ, and not only the access.
   C has the same rule, since with such a pointer the address of a `const int`
   could be put in an `int*`, and the `const int` then changed through that. *)
let sees ~(from : slot) ~(into : slot) =
  both_access from.access into.access = into.access
  && promises ~from:from.alignment ~into:into.alignment
  && keeps_aliasing ~from:from.ty ~into:into.ty
  && pointee_converts ~from:from.ty ~into:into.ty

(* As `void*`, which can point to anything but a function. *)
let sees_untyped ~(from : slot) ~(into : slot) =
  match from.ty with
  | Function _ -> false
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _
  | Error ->
      keeps_aliasing ~from:from.ty ~into:into.ty
      && sees ~from:{ from with ty = Void; alignment = Own } ~into

(* The arms for an optional take one `?` off at a time:

     int*   to  const int*?     is  int*  to  const int*
     int*?  to  const int*?     is  int*  to  const int*?, as above
     int*?  to  int*            no arm: it may be null *)
let rec coerces ~(from : slot) ~into =
  match (from.ty, into) with
  | Pointer from, Pointer into ->
      let from = pointee from and into = pointee into in
      (not (slots_agree from into))
      && (sees ~from ~into || sees_untyped ~from ~into)
  | Slice from, Slice into ->
      let from = element from and into = element into in
      (not (slots_agree from into)) && sees ~from ~into
  | Array { element = ty; _ }, Slice into ->
      sees ~from:{ from with ty } ~into:(element into)
  | Nullptr, Optional (Pointer _) -> true
  | Optional from, Optional into -> coerces ~from:(mutable_ from) ~into
  | ty, Optional inner ->
      (not (agrees ty into)) && (agrees ty inner || coerces ~from ~into:inner)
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
  | Integer a, Integer b -> Integer (Integer.common a b)
  | _ -> failwith "the common type of what is not a number"

let rec forgets_null ~from ~into =
  match (from, into) with
  | Optional _, Pointer _ -> true
  | Optional from, Optional into -> forgets_null ~from ~into
  | (Pointer _ as from), Optional into -> forgets_null ~from ~into
  | Pointer { pointee = from; _ }, Pointer { pointee = into; _ }
  | Slice { element = from; _ }, Slice { element = into; _ } ->
      forgets_null ~from ~into
  | Array { element = from; _ }, Array { element = into; _ } ->
      forgets_null ~from ~into
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ),
      _ ) ->
      false

let points_to_function = function
  | Pointer { pointee = Function _; _ }
  | Optional (Pointer { pointee = Function _; _ }) ->
      true
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Slice _ | Error ->
      false

let rec can_be_restrict = function
  | Pointer { pointee = Function _; _ } -> false
  | Pointer _ | Error -> true
  | Optional ty | Array { element = ty; _ } -> can_be_restrict ty
  | Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Slice _ ->
      false

let abstract = function
  | Abstract symbol -> Some symbol
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Array _ | Slice _
  | Error ->
      None

let reconcile a b = if agrees a b then a else Error
let reconcile_slots a b : slot = if slots_agree a b then a else mutable_ Error

let members_of = function
  | Members { members; _ }
  | Alternatives { members; _ }
  | Cases { cases = members; _ } ->
      members

let with_members members = function
  | Members body -> Members { body with members }
  | Alternatives body -> Alternatives { body with members }
  | Cases { tag; cases = _ } -> Cases { tag; cases = members }

let substitute_body substitution body =
  let member (member : member) =
    { member with slot = substitute substitution member.slot }
  in
  with_members (Iarray.map member (members_of body)) body

let all_members structs id =
  match Body_id.Map.find_opt id structs with
  | Some body -> members_of body
  | None -> failwith "the members of a struct whose body is not known"

let member_at structs id index =
  let members = all_members structs id in
  if index < Iarray.length members then Some (Iarray.get members index)
  else None

let is_padding { name; bits; _ } = Option.is_none name && Option.is_some bits

let members structs id =
  all_members structs id |> Iarray.to_list
  |> List.mapi (fun index member -> (index, member))
  |> List.filter (fun (_, member) -> not (is_padding member))

let rec has_any_alignment = function
  | Bool -> true
  | Integer integer -> Integer.width integer = 8
  | Array { element; _ } -> has_any_alignment element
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
    | Struct id | Union id | Enum_union id -> (
        let held = Body_id.Set.add id held in
        match Body_id.Map.find_opt id structs with
        | Some body ->
            Iarray.fold_left
              (fun held member -> add held member.slot.ty)
              held (members_of body)
        | None -> held)
    | Optional ty | Array { element = ty; _ } -> add held ty
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Slice _ | Nullptr
    | Function _ | Enum _ | Abstract _ | Error ->
        held
  in
  add Body_id.Set.empty ty

let holds_by_value structs target ty =
  held_by_value structs ty |> Body_id.Set.mem target

let needs_first structs target ty =
  let rec add needed = function
    | (Struct id | Union id | Enum_union id) when Body_id.Set.mem id needed ->
        needed
    | Struct id | Union id | Enum_union id ->
        Body_id.Map.find_opt id structs
        |> Option.fold ~none:[] ~some:(fun body ->
            Iarray.to_list (members_of body))
        |> List.fold ~init:(Body_id.Set.add id needed) (fun needed member ->
            add needed member.slot.ty)
    | Optional ty -> add needed ty
    | Array { element; _ } -> add needed element
    | Pointer { pointee = ty; _ } | Slice { element = ty; _ } ->
        add_elements needed ty
    | Function { params; result; is_variadic = _ } ->
        List.fold ~init:needed add_elements (result :: Iarray.to_list params)
    | Integer _ | Floating _ | Bool | Void | Nullptr | Enum _ | Abstract _
    | Error ->
        needed
  (* Only an array there needs what its elements are. *)
  and add_elements needed ty =
    match ty with
    | Struct _ | Union _ | Enum_union _ -> needed
    | Array _ | Optional _ | Pointer _ | Slice _ | Function _ | Integer _
    | Floating _ | Bool | Void | Nullptr | Enum _ | Abstract _ | Error ->
        add needed ty
  in
  add Body_id.Set.empty ty |> Body_id.Set.mem target

(* Whether a [ty] has no byte that is not in one of the structs in it. *)
let rec is_only_structs = function
  | Struct _ | Union _ | Void -> true
  | Array { element; _ } -> is_only_structs element
  | Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Slice _ | Nullptr
  | Function _ | Enum _ | Enum_union _ | Abstract _ | Error ->
      false

(* Each struct is looked at once, however many of it there are. *)
let has_size_zero structs ty =
  let member_has_none { slot; bits; _ } =
    match bits with
    | Some { width; _ } -> width = 0
    | None -> is_only_structs slot.ty
  in
  let body_has_none id =
    match Body_id.Map.find_opt id structs with
    | Some body -> members_of body |> Iarray.for_all member_has_none
    | None -> false
  in
  is_only_structs ty
  && held_by_value structs ty |> Body_id.Set.for_all body_has_none

(* [holds] is asked of the value, and of each member of what it has in it. For a
   [Line] with `type Point = struct { int x; int y; };` and
   `type Line = struct { Point[2] ends; };` that is the [Line], the [Point[2]],
   and the two [int]. A [Point] is asked about once, however many there are. *)
let for_all_parts structs (slot : slot) ~holds =
  holds slot
  && held_by_value structs slot.ty
     |> Body_id.Set.for_all (fun id ->
         members structs id |> List.for_all (fun (_, { slot; _ }) -> holds slot))

let is_assignable structs slot =
  let holds ({ access; _ } : slot) =
    match access.constness with Const -> false | Mutable -> true
  in
  for_all_parts structs slot ~holds

type bracket = Fixed of int | Unknown_length

(* The brackets after an element, the outermost first, as they are written:
   `[2]` and `[3]` and the element `int` for `int[2][3]`. A slice with a
   qualifier of its own, as in `int[] const[2]`, ends the brackets, as the
   qualifier has to be written between them. *)
let rec bracketed (slot : slot) =
  match slot with
  | { ty = Array { element; length }; _ } ->
      let brackets, element = bracketed { slot with ty = element } in
      (Fixed length :: brackets, element)
  | { ty = Slice slice; access; alignment = Own } when access = full_access ->
      let brackets, element = bracketed (element slice) in
      (Unknown_length :: brackets, element)
  | {
   ty =
     ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
     | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
     | Slice _ | Error );
   _;
  } ->
      ([], slot)

let pp_bracket ppf = function
  | Fixed length -> Format.fprintf ppf "[%d]" length
  | Unknown_length -> Format.pp_print_string ppf "[]"

type named = {
  file : Symbol.Named_file.t;
  owner : Symbol.Owner.t;
  short : string;
}
(** A type that is written with a name, or as [struct { ... }] if it has none.
*)

let named_body ~unnamed id =
  {
    file = Body_id.file id;
    owner = Body_id.owner id;
    short = Body_id.name id |> Option.value ~default:unnamed;
  }

let named_struct = named_body ~unnamed:"struct { ... }"
let named_union = named_body ~unnamed:"union { ... }"
let named_enum_union = named_body ~unnamed:"enum union { ... }"
let named_enum = named_body ~unnamed:"enum { ... }"

let named_abstract symbol =
  {
    file = Module (Symbol.module_id symbol);
    owner = Symbol.owner symbol;
    short = Symbol.name symbol;
  }

let pp_short ppf { short; _ } = Format.pp_print_string ppf short

(* The file that a name is written with. One of a parameter has none, as the body
   writes `elem::Key`. The file that it belongs to can also be another one than has
   the line: a functor in the module type of `sigs.clm` has its own parameters in
   each file that uses the module type. *)
let file_of { file; owner; _ } =
  match owner with
  | Parameter _ -> None
  | In_file _ | Module _ | Module_type | Functor _ | Application _ -> Some file

(* Whether the functor of a parameter is written too. It is for two parameters of
   one name:

     module store(elem : Any) : {
         module view(elem : Any) : { int size(elem::Key* key); };
     };

   Here `elem::Key` is a `store::elem::Key` or a `view::elem::Key`. *)
type parameters = By_name | With_functor

let functor_of_parameter { owner; _ } =
  match owner with
  | Parameter { of_functor; _ } -> of_functor
  | In_file _ | Module _ | Module_type | Functor _ | Application _ -> []

let pp_with_module ~parameters ~file_name ppf ({ owner; short; _ } as named) =
  let inside =
    Symbol.Owner.segments owner
    |> List.map (Symbol.Application.segment_text ~file_name)
  in
  let functor_ =
    match parameters with
    | By_name -> []
    | With_functor -> functor_of_parameter named
  in
  Option.to_list (file_of named |> Option.map file_name) @ functor_ @ inside
  |> List.iter (Format.fprintf ppf "%s::");
  Format.pp_print_string ppf short

(* How a message about these types writes their modules. *)
let file_names named =
  named
  |> List.concat_map (fun ({ owner; _ } as named) ->
      Option.to_list (file_of named)
      @ Symbol.Application.named_files (Symbol.Owner.segments owner))
  |> Symbol.Named_file.distinguishing_names

(* The three printers are made together, as each needs the others. [pp_named] is
   what makes [pp_qualified] differ from [pp_slot]. A qualifier goes after a type
   that ends in `*`, `?` or `[]`, and before any other: `int* const`,
   `const int`. *)
type printers = {
  pp : Format.formatter -> t -> unit;
  pp_slot : Format.formatter -> slot -> unit;
  pp_signature : Format.formatter -> signature -> unit;
}

let pp_with pp_named =
  let rec pp ppf ty = pp_slot ppf (mutable_ ty)
  and pp_value ppf = function
    | Integer ty -> Integer.pp ppf ty
    | Floating ty -> Floating.pp ppf ty
    | Bool -> Format.pp_print_string ppf "bool"
    | Void -> Format.pp_print_string ppf "void"
    | Pointer pointer -> Format.fprintf ppf "%a*" pp_slot (pointee pointer)
    | Optional ty -> Format.fprintf ppf "%a?" pp ty
    | Nullptr -> Format.pp_print_string ppf "nullptr_t"
    | Struct id -> pp_named ppf (named_struct id)
    | Union id -> pp_named ppf (named_union id)
    | Enum_union id -> pp_named ppf (named_enum_union id)
    | Enum { id; _ } -> pp_named ppf (named_enum id)
    | Abstract symbol -> pp_named ppf (named_abstract symbol)
    | (Array _ | Slice _) as ty -> pp_bracketed ppf (mutable_ ty)
    | Function signature -> pp_signature ppf signature
    | Error -> Format.pp_print_char ppf '_'
  and pp_bracketed ppf slot =
    let brackets, element = bracketed slot in
    pp_slot ppf element;
    List.iter (pp_bracket ppf) brackets
  and pp_slot ppf (slot : slot) =
    let ty = drop_outer_restrict slot.ty in
    match (place_text slot.alignment (qualifiers slot), ty) with
    | None, _ | Some _, Error -> pp_value ppf ty
    | Some _, Array _ -> pp_bracketed ppf slot
    | ( Some text,
        ( Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
        | Struct _ | Union _ | Enum_union _ | Abstract _ ) ) ->
        Format.fprintf ppf "%s %a" text pp_value ty
    | Some text, (Pointer _ | Optional _ | Slice _) ->
        Format.fprintf ppf "%a %s" pp_value ty text
  and pp_signature ppf { params; result; is_variadic } =
    let pp_sep ppf () = Format.pp_print_string ppf ", " in
    let rest =
      match is_variadic with
      | true when Iarray.length params = 0 -> "..."
      | true -> ", ..."
      | false -> ""
    in
    Format.fprintf ppf "%a(%a%s)" pp result
      (Format.pp_print_list ~pp_sep pp)
      (Iarray.to_list params) rest
  in
  { pp; pp_slot; pp_signature }

(* A struct or a union has a zero here, as [for_all_parts] asks about its
   members one by one. *)
let has_zero structs enums ty =
  let rec holds ({ ty; _ } : slot) =
    match ty with
    | Integer _ | Floating _ | Bool | Optional _ | Struct _ | Union _ | Error ->
        true
    | Array { element; _ } -> holds (mutable_ element)
    | Enum { id; _ } ->
        Body_id.Map.find_opt id enums
        |> Option.exists
             (List.exists (fun { value; _ } -> Z.equal value Z.zero))
    | Void | Pointer _ | Nullptr | Function _ | Enum_union _ | Abstract _
    | Slice _ ->
        false
  in
  for_all_parts structs (mutable_ ty) ~holds

let rec member_without_zero structs enums id =
  members structs id
  |> List.find_opt (fun (_, { slot; _ }) ->
      not (has_zero structs enums slot.ty))
  |> Option.map (fun (_, member) ->
      match member with
      | { name = None; slot = { ty = Struct inner | Union inner; _ }; _ } ->
          member_without_zero structs enums inner
          |> Option.value ~default:member
      | { name = Some _ | None; _ } -> member)

let { pp; pp_slot; pp_signature } = pp_with pp_short

let rec named_in = function
  | Struct id -> [ named_struct id ]
  | Union id -> [ named_union id ]
  | Enum_union id -> [ named_enum_union id ]
  | Enum { id; _ } -> [ named_enum id ]
  | Abstract symbol -> [ named_abstract symbol ]
  | Pointer { pointee = ty; _ }
  | Slice { element = ty; _ }
  | Array { element = ty; _ }
  | Optional ty ->
      named_in ty
  | Function { params; result; _ } ->
      List.concat_map named_in (result :: Iarray.to_list params)
  | Integer _ | Floating _ | Bool | Void | Nullptr | Error -> []

let pp_qualified ppf (slot : slot) =
  let file_name = file_names (named_in slot.ty) in
  let { pp_slot; _ } =
    pp_with (pp_with_module ~parameters:By_name ~file_name)
  in
  pp_slot ppf slot

let full_text ~parameters named =
  Format.asprintf "%a"
    (pp_with_module ~parameters ~file_name:Symbol.Named_file.text)
    named

type types_of_name = {
  in_own_body : String.Set.t;  (** those that a body in braces has for itself *)
  others : String.Set.t;
}
(** The types with one name, such as `Node`, each written with its module. The
    whole path of a module tells it from any other. *)

let is_in_own_body { owner; _ } =
  match owner with
  | In_file (_ :: _)
  | Functor { path = _ :: _; declared = By_body; _ }
  | Application { path = _ :: _; declared = By_body; _ } ->
      true
  | In_file []
  | Module _ | Module_type | Parameter _ | Functor _ | Application _ ->
      false

let text_with_whole_path = full_text ~parameters:With_functor

let types_by_name named =
  let add types ({ short; _ } as named) =
    let text = String.Set.add (text_with_whole_path named) in
    String.Map.update short
      (fun known ->
        let { in_own_body; others } =
          Option.value known
            ~default:
              { in_own_body = String.Set.empty; others = String.Set.empty }
        in
        Some
          (if is_in_own_body named then
             { in_own_body = text in_own_body; others }
           else { in_own_body; others = text others }))
      types
  in
  List.fold ~init:String.Map.empty add named

(* Whether [named] is the type that the body of a module has for itself, and the
   message is also about the one that the module type of that module shows. Both
   have the same path, and in the body the first is written without it. *)
let is_own_version types named =
  is_in_own_body named
  && String.Map.find_opt named.short types
     |> Option.exists (fun { others; _ } ->
         String.Set.mem (text_with_whole_path named) others)

let stands_for_several { in_own_body; others } =
  String.Set.cardinal in_own_body + String.Set.cardinal others > 1

(* Names of parameters are enough, unless two of [named] have the same one. *)
let distinguishing_parameters named =
  let count parameters =
    List.map (full_text ~parameters) named
    |> String.Set.of_list |> String.Set.cardinal
  in
  if count By_name = count With_functor then By_name else With_functor

let distinguishing_texts (a : slot) (b : slot) =
  let named = named_in a.ty @ named_in b.ty in
  let types = types_by_name named in
  let is_ambiguous ({ short; _ } as named) =
    String.Map.find_opt short types |> Option.exists stands_for_several
    && not (is_own_version types named)
  in
  let ambiguous = List.filter is_ambiguous named in
  let file_name = file_names ambiguous
  and parameters = distinguishing_parameters ambiguous in
  let { pp_slot; _ } =
    pp_with (fun ppf named ->
        if is_ambiguous named then
          pp_with_module ~parameters ~file_name ppf named
        else pp_short ppf named)
  in
  (Format.asprintf "%a" pp_slot a, Format.asprintf "%a" pp_slot b)
