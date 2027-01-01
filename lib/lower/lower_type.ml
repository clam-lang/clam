let rec ty : Ty.t -> Core.ty = function
  | Integer ty | Enum { underlying = ty; _ } -> Integer ty
  | Floating ty -> Floating ty
  | Bool -> Bool
  | Nullptr -> Core_type.pointer_to (Core_type.unqualified Void)
  | Pointer { pointee = Function called; _ } ->
      Function_pointer (signature called)
  | Pointer { pointee; access; alignment; aliasing } ->
      Pointer { pointee = ty pointee; access; alignment; aliasing }
  | Optional (Pointer _ as pointer) -> ty pointer
  | Optional _ -> failwith "an optional that is not a pointer"
  | Struct id | Union id | Enum_union id -> Adt id
  | Array { element; length } -> Array { element = ty element; length }
  | Slice { element; access; alignment } ->
      Slice { element = ty element; access; alignment }
  | Function _ -> failwith "a value of a function type"
  | Void -> Void
  | Abstract symbol -> Abstract symbol
  | Error -> failwith "a type that was reported reached Lower"

and slot ({ ty = t; access; alignment } : Ty.slot) : Core.slot =
  { ty = ty t; access; alignment }

and signature ({ params; result; is_variadic } : Ty.signature) : Core.signature
    =
  { params = Iarray.map ty params; result = ty result; is_variadic }

let integer_type : Ty.t -> Integer.t = function
  | Integer ty | Enum { underlying = ty; _ } -> ty
  | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Function _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ | Error
    ->
      failwith "an integer of another type"

let floating_type : Ty.t -> Floating.t = function
  | Floating ty -> ty
  | Integer _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Function _
  | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _
  | Error ->
      failwith "a floating number of another type"

let member
    ({ index; name; is_bit_field; range = _; is_unaligned = _ } : Typed.member)
    : Core.member =
  { index; name; is_bit_field }
