open Core

let pointee = function
  | Pointer ty -> ty
  | Integer _ | Floating _ | Bool | Void | Function_pointer _ | Adt _
  | Abstract _ | Array _ | Slice _ ->
      failwith "what a value of another type points to"

let element = function
  | Array { element; _ } | Slice element -> element
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Adt _ | Abstract _ ->
      failwith "the elements of another type"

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
  | Text { element; _ } -> Pointer (Integer element)
  | Zero ty -> ty
  | Pointer_to_nothing element -> Pointer element

let of_root = function Local { ty; _ } | Global { ty; _ } -> ty

let of_projection outer = function
  | Deref | Pointed_element _ -> pointee outer
  | Member { ty; _ } | Payload { ty; _ } -> ty
  | Tag ty -> Integer ty
  | Slice_pointer -> Pointer (element outer)
  | Slice_length -> Integer Integer.size
  | Element _ -> element outer

let of_projections outer = List.fold ~init:outer of_projection
let of_place { root; projections } = of_projections (of_root root) projections

let of_aggregate = function
  | Make_struct (id, _) | Make_union { id; _ } | Make_case { id; _ } -> Adt id
  | Make_array { element; values } ->
      Array { element; length = List.length values }
  | Make_slice { element; _ } -> Slice element

let rec of_static : static -> ty = function
  | Constant constant -> of_constant constant
  | Address_of { root; projections } ->
      Pointer (of_projections (of_static_root root) projections)
  | Cast (ty, _) -> ty
  | Aggregate aggregate -> of_aggregate aggregate

and of_static_root = function
  | Variable { ty; _ } -> ty
  | Pointed_to pointer -> pointee (of_static pointer)

let of_operand = function
  | Constant constant -> of_constant constant
  | Load place -> of_place place

let of_rvalue = function
  | Use operand | Floating_negate operand -> of_operand operand
  | Address_of place -> Pointer (of_place place)
  | Aggregate aggregate -> of_aggregate aggregate
  | Cast (ty, _) | Assert_present { ty; _ } -> ty
  | Check_position _ -> Integer Integer.size
  | In_range { ty; _ }
  | Floating_to_integer { into = ty; _ }
  | Arith { ty; _ }
  | Bit_not (ty, _) ->
      Integer ty
  | Floating_arith { ty; _ } -> Floating ty
  | Compare _ | Not _ -> Bool
