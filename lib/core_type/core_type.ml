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
  | Address _ | Struct_value _ | Union_value _ | Case_value _ | Array_value _
  | Zero_value | Slice_value _ ->
      failwith "a constant that is only in the value of a variable"

let rec of_expr : expr -> ty = function
  | Constant constant -> of_constant constant
  | Member_of { ty; _ } | Zero ty | Cast (ty, _) | Assert_present { ty; _ } ->
      ty
  | Load place -> of_place place
  | Address_of place -> Pointer (of_place place)
  | Make_struct (id, _) | Make_union { id; _ } | Make_case { id; _ } -> Adt id
  | Make_array { element; values } ->
      Array { element; length = List.length values }
  | Make_slice { element; _ } -> Slice element
  | Pointer_to_nothing element -> Pointer element
  | Slice_pointer slice -> Pointer (element (of_expr slice))
  | Slice_length _ | Check_position _ -> Integer Integer.size
  | In_range { ty; _ }
  | Floating_to_integer { into = ty; _ }
  | Arith { ty; _ }
  | Bit_not (ty, _) ->
      Integer ty
  | Floating_arith { ty; _ } -> Floating ty
  | Floating_negate operand -> of_expr operand
  | Compare _ | Not _ -> Bool
  | Select { then_; _ } -> of_expr then_

and of_place : place -> ty = function
  | Local { ty; _ } | Global { ty; _ } | Member { ty; _ } | Payload { ty; _ } ->
      ty
  | Deref pointer | Pointed_element (pointer, _) -> pointee (of_expr pointer)
  | Tag { ty; _ } -> Integer ty
  | Element (array, _) -> element (of_place array)
