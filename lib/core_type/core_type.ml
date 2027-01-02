open Core

let rank : ty -> int = function
  | Bool -> 0
  | Void -> 1
  | Integer _ -> 2
  | Floating _ -> 3
  | Pointer _ -> 4
  | Function_pointer _ -> 5
  | Adt _ -> 6
  | Abstract _ -> 7
  | Array _ -> 8
  | Slice _ -> 9

let global_rank : global -> int = function
  | Native _ -> 0
  | C_symbol _ -> 1
  | Header_function _ -> 2
  | Header_variable _ -> 3
  | Header_macro _ -> 4

let compare_access (a : Qualifier.access) b = Stdlib.compare a b
let compare_alignments (a : Qualifier.alignment) b = Stdlib.compare a b

(* These name each field of a record, as the compiler then finds one that is
   added and not compared. *)
let rec compare (a : ty) (b : ty) =
  match (a, b) with
  | Integer a, Integer b -> Stdlib.compare a b
  | Floating a, Floating b -> Stdlib.compare a b
  | Pointer { pointee; access; alignment; aliasing }, Pointer b ->
      Order.lexicographic
        [
          (fun () -> compare pointee b.pointee);
          (fun () -> compare_access access b.access);
          (fun () -> compare_alignments alignment b.alignment);
          (fun () -> Stdlib.compare aliasing b.aliasing);
        ]
  | Function_pointer a, Function_pointer b -> compare_signatures a b
  | Adt a, Adt b -> Symbol.Body_id.compare a b
  | Abstract a, Abstract b -> Symbol.compare a b
  | Array { element; length }, Array b ->
      Order.lexicographic
        [
          (fun () -> compare element b.element);
          (fun () -> Int.compare length b.length);
        ]
  | Slice { element; access; alignment }, Slice b ->
      Order.lexicographic
        [
          (fun () -> compare element b.element);
          (fun () -> compare_access access b.access);
          (fun () -> compare_alignments alignment b.alignment);
        ]
  | ( ( Bool | Void | Integer _ | Floating _ | Pointer _ | Function_pointer _
      | Adt _ | Abstract _ | Array _ | Slice _ ),
      _ ) ->
      Int.compare (rank a) (rank b)

and compare_signatures { params; result; is_variadic } b =
  Order.lexicographic
    [
      (fun () -> compare result b.result);
      (fun () ->
        List.compare compare (Iarray.to_list params) (Iarray.to_list b.params));
      (fun () -> Bool.compare is_variadic b.is_variadic);
    ]

let compare_slots ({ ty; access; alignment } : slot) (b : slot) =
  Order.lexicographic
    [
      (fun () -> compare ty b.ty);
      (fun () -> compare_access access b.access);
      (fun () -> compare_alignments alignment b.alignment);
    ]

let equal a b = compare a b = 0
let equal_signatures a b = compare_signatures a b = 0

let compare_globals (a : global) (b : global) =
  match (a, b) with
  | Native a, Native b -> Symbol.compare a b
  | C_symbol a, C_symbol b ->
      Order.lexicographic
        [
          (fun () -> String.compare a.name b.name);
          (fun () -> Bool.compare a.never_returns b.never_returns);
        ]
  | Header_function a, Header_function b | Header_macro a, Header_macro b ->
      String.compare a b
  | Header_variable a, Header_variable b ->
      Order.lexicographic
        [
          (fun () -> String.compare a.name b.name);
          (fun () -> compare_slots a.slot b.slot);
        ]
  | ( ( Native _ | C_symbol _ | Header_function _ | Header_variable _
      | Header_macro _ ),
      _ ) ->
      Int.compare (global_rank a) (global_rank b)

let compare_imports a b =
  match (a, b) with
  | Import_function (a, signature), Import_function (b, other) ->
      Order.lexicographic
        [
          (fun () -> compare_globals a b);
          (fun () -> compare_signatures signature other);
        ]
  | Import_variable (a, slot), Import_variable (b, other) ->
      Order.lexicographic
        [
          (fun () -> compare_globals a b); (fun () -> compare_slots slot other);
        ]
  | Import_function _, Import_variable _ -> -1
  | Import_variable _, Import_function _ -> 1

let equal_globals a b = compare_globals a b = 0
let equal_imports a b = compare_imports a b = 0

let unqualified ty : slot =
  { ty; access = Qualifier.full_access; alignment = Own }

let rec drop_outer_restrict = function
  | Pointer pointer -> Pointer { pointer with aliasing = May_alias }
  | Array { element; length } ->
      Array { element = drop_outer_restrict element; length }
  | ( Integer _ | Floating _ | Bool | Void | Function_pointer _ | Adt _
    | Abstract _ | Slice _ ) as ty ->
      ty

(* [ty] with what the type of a pointer says in Core and not in C: the alignment
   of what it points to, and a `restrict` on a parameter or a result itself. A
   slice and an array are each a struct in the C, which has its own name for each
   type of element, so nothing is left out in one. *)
let rec as_in_c = function
  | Pointer ({ pointee; _ } as pointer) ->
      Pointer { pointer with pointee = as_in_c pointee; alignment = Own }
  | Function_pointer signature -> Function_pointer (signature_as_in_c signature)
  | ( Integer _ | Floating _ | Bool | Void | Adt _ | Abstract _ | Array _
    | Slice _ ) as ty ->
      ty

and signature_as_in_c { params; result; is_variadic } =
  let itself ty = drop_outer_restrict (as_in_c ty) in
  { params = Iarray.map itself params; result = itself result; is_variadic }

let signatures_compatible a b =
  equal_signatures (signature_as_in_c a) (signature_as_in_c b)

(* That of the pointers in an array, if it is one: C has the `restrict` on the
   elements. *)
let rec aliasing : ty -> Qualifier.aliasing = function
  | Pointer { aliasing; _ } -> aliasing
  | Array { element; _ } -> aliasing element
  | Integer _ | Floating _ | Bool | Void | Function_pointer _ | Adt _
  | Abstract _ | Slice _ ->
      May_alias

let qualifiers ({ ty; access; alignment = _ } : slot) : Qualifier.qualifiers =
  { access; aliasing = aliasing ty }

let rec is_subtype sub super =
  match (sub, super) with
  | Pointer a, Pointer b ->
      (a.aliasing = b.aliasing || b.aliasing = May_alias)
      && Qualifier.promises ~from:a.alignment ~into:b.alignment
      && a.access = b.access && equal a.pointee b.pointee
  | Function_pointer a, Function_pointer b -> is_subsignature a b
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
      | Adt _ | Abstract _ | Array _ | Slice _ ),
      _ ) ->
      equal sub super

and is_subsignature sub super =
  let takes wanted given = is_subtype given wanted in
  sub.is_variadic = super.is_variadic
  && is_subtype sub.result super.result
  && Iarray.equal takes sub.params super.params

let imported = function
  | Import_function (global, _) | Import_variable (global, _) -> global

let pointer_to ({ ty; access; alignment } : slot) =
  Pointer { pointee = ty; access; alignment; aliasing = May_alias }

let slice_of ({ ty; access; alignment } : slot) =
  Slice { element = ty; access; alignment }

let pointee : ty -> slot = function
  | Pointer { pointee; access; alignment; aliasing = _ } ->
      { ty = pointee; access; alignment }
  | Integer _ | Floating _ | Bool | Void | Function_pointer _ | Adt _
  | Abstract _ | Array _ | Slice _ ->
      failwith "what a value of another type points to"

let array_element = function
  | Array { element; _ } -> element
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Adt _ | Abstract _ | Slice _ ->
      failwith "the elements of what is not an array"

let slice_element : ty -> slot = function
  | Slice { element; access; alignment } -> { ty = element; access; alignment }
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Adt _ | Abstract _ | Array _ ->
      failwith "the elements of what is not a slice"

let slice_members element =
  Iarray.of_list
    [
      Whole (unqualified (pointer_to element));
      Whole (unqualified (Integer Integer.size));
    ]

let signature = function
  | Function_pointer signature -> signature
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Adt _ | Abstract _
  | Array _ | Slice _ ->
      failwith "the function that a value of another type points to"

let of_constant : constant -> ty = function
  | Integer_value { ty; _ } -> Integer ty
  | Floating_value { ty; _ } -> Floating ty
  | Bool_value _ -> Bool
  | Null ty -> ty
  | Function { signature; _ } -> Function_pointer signature
  | Text { element; _ } ->
      pointer_to
        { ty = Integer element; access = Qualifier.read_only; alignment = Own }
  | Zero ty -> ty
  | Align_of _ -> Integer Integer.size

let of_root = function Local { slot; _ } | Global { slot; _ } -> slot

let is_through_pointer : projection -> bool = function
  | Deref | Deref_element _ -> true
  | Member _ | Tag _ | Element _ -> false

let rec is_bit_field = function
  | [] -> false
  | [ Member { member = { is_bit_field; _ }; _ } ] -> is_bit_field
  | _ :: rest -> is_bit_field rest

(* What a part of a place with the alignment [outer] has at least, if it is
   declared with [declared]. *)
let alignment_of_part ~(outer : Qualifier.alignment)
    ~(declared : Qualifier.alignment) : Qualifier.alignment =
  match (outer, declared) with
  | (Own | More _), _ -> declared
  | Less outer, Less declared -> Less (Int.min outer declared)
  | Less _, (Own | More _) -> outer

(* A part of a place has the access that both allow: a member of a `const`
   struct is `const`. Behind a pointer only the type of the pointer counts, so for
   `int* const p`, `*p` can be assigned to. *)
let of_projection (outer : slot) projection : slot =
  let part (slot : slot) =
    {
      slot with
      access = Qualifier.both_access outer.access slot.access;
      alignment =
        alignment_of_part ~outer:outer.alignment ~declared:slot.alignment;
    }
  in
  match projection with
  | Deref -> pointee outer.ty
  | Deref_element _ ->
      let first = pointee outer.ty in
      let alignment = alignment_of_part ~outer:first.alignment ~declared:Own in
      { first with alignment }
  | Member { slot; _ } -> part slot
  | Tag ty -> part (unqualified (Integer ty))
  | Element _ -> part (unqualified (array_element outer.ty))

let of_place { root; projections } =
  List.fold ~init:(of_root root) of_projection projections

let of_aggregate = function
  | Make_struct (ty, _) -> ty
  | Make_union { id; _ } | Make_case { id; _ } -> Adt id
  | Make_array { element; values } ->
      Array { element; length = Iarray.length values }

let of_static : static -> ty = function
  | Constant constant -> of_constant constant
  | Address_of { slot; root = _; projections = _ } -> pointer_to slot
  | Cast (ty, _) -> ty
  | Aggregate aggregate -> of_aggregate aggregate

let of_operand = function
  | Constant constant -> of_constant constant
  | Load place -> drop_outer_restrict (of_place place).ty

let of_rvalue = function
  | Use operand -> of_operand operand
  | Address_of { slot; place = _ } -> pointer_to slot
  | Aggregate aggregate -> of_aggregate aggregate
  | Cast (ty, _) | Assert_present { ty; _ } -> ty
  | Check_bound _ -> Integer Integer.size
  | In_range { ty; _ }
  | Floating_to_integer { into = ty; _ }
  | Arith { ty; _ }
  | Bit_not (ty, _) ->
      Integer ty
  | Floating_arith { ty; _ } | Floating_negate (ty, _) -> Floating ty
  | Compare _ | Not _ -> Bool

(* What a value of the type has in it. Padding is no member. *)
let slots_of = function
  | Struct members | Union members ->
      Iarray.to_list members
      |> List.filter_map (function
        | Whole slot | Bits { slot; _ } -> Some slot
        | Padding _ -> None)
  | Enum_union { payloads; _ } -> Iarray.to_list payloads

let declaration_of ({ id; number; body; layout = _ } : adt) : declaration =
  let adt_kind =
    match body with
    | Struct _ -> A_struct
    | Union _ -> A_union
    | Enum_union _ -> An_enum_union
  in
  { id; number; adt_kind }

let is_assignable adts =
  let known = ref Symbol.Body_id.Map.empty in
  let rec holds ({ ty; access; alignment = _ } : slot) =
    match (access.constness, ty) with
    | Const, _ -> false
    | Mutable, Adt id -> adt_holds id
    | Mutable, Array { element; _ } -> holds (unqualified element)
    | ( Mutable,
        ( Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
        | Abstract _ | Slice _ ) ) ->
        true
  and adt_holds id =
    match Symbol.Body_id.Map.find_opt id !known with
    | Some answer -> answer
    | None ->
        let answer =
          Symbol.Body_id.Map.find_opt id adts
          |> Option.fold ~none:[] ~some:(fun { body; _ } -> slots_of body)
          |> List.for_all holds
        in
        known := Symbol.Body_id.Map.add id answer !known;
        answer
  in
  holds
