module Build = Core_build
open Lower_type
open State

let size length : Core.constant =
  Integer_value { ty = Integer.size; value = Z.of_int length }

let index index : Core.index =
  Index_constant { ty = Integer.size; value = Z.of_int index }

let nothing : Core.constant = Zero Void

let zero : Core.ty -> Core.constant = function
  | Integer ty -> Integer_value { ty; value = Z.zero }
  | Floating ty -> Floating_value { ty; value = Floating.zero }
  | (Pointer _ | Function_pointer _) as ty -> Null ty
  | Void | Bool | Adt _ | Abstract _ | Array _ | Slice _ ->
      failwith "the zero of another type"

let integer (t : Ty.t) value = Core.Integer_value { ty = integer_type t; value }

let floating (t : Ty.t) value =
  Core.Floating_value { ty = floating_type t; value }

let one (t : Ty.t) =
  match t with Floating _ -> floating t Floating.one | _ -> integer t Z.one

let address_of_variable global slot : Core.static =
  Address_of { root = Variable { global; slot }; projections = []; slot }

(* The address of what the projection leads to from what is at this one. The
   address of a variable gets one more projection. From a cast the path starts
   anew, at what the pointer of the new type points to:

   {v
     &a          , member y   ->   &a.y
     (B* )&a     , member y   ->   &((B* )&a)->y
   v} *)
let part_of (address : Core.static) projection : Core.static =
  let slot =
    Core_type.of_projection
      (Core_type.pointee (Core_type.of_static address))
      projection
  in
  match address with
  | Address_of { root; projections; slot = _ } ->
      Address_of { root; projections = projections @ [ projection ]; slot }
  | Cast _ ->
      let root : Core.static_root = Variable_at address in
      Address_of { root; projections = [ projection ]; slot }
  | Constant _ | Aggregate _ -> failwith "a part of what is not an address"

(* `&((B* )&a).y` is the variable `a` with the path [As B; To_member y]. Each
   step is applied to the address so far. *)
let address st ({ variable; path } : Typed.address) : Core.static =
  let step (address : Core.static) : Typed.step -> Core.static = function
    | To_member m ->
        let outer = Core_type.pointee (Core_type.of_static address) in
        part_of address (member_projection st outer.ty m)
    | To_element i -> part_of address (Element (index i))
    | As held -> Cast (Core_type.pointer_to (slot held), address)
  in
  let global, slot = global_variable st variable in
  let whole = address_of_variable global slot in
  List.fold ~init:whole step path

(* A cast in the program, which [Check] has recorded in the type of the value.
   It is only for that. To add one because a constant does not fit its variable
   would hide a wrong address from [Core_check]. *)
let converted into value : Core.static =
  if Core_type.equal (Core_type.of_static value) into then value
  else Cast (into, value)

let adt_id : Core.ty -> Symbol.Body_id.t = function
  | Adt id -> id
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Abstract _ | Array _ | Slice _ ->
      failwith "the members of another type"

(* The address with the alignment of [slot], which [Check] has found. [part_of]
   gives one that is sure and can be too low. *)
let aligned_as ({ alignment; _ } : Core.slot) : Core.static -> Core.static =
  function
  | Address_of ({ slot; _ } as address) ->
      Address_of { address with slot = { slot with alignment } }
  | (Cast _ | Constant _ | Aggregate _) as other -> other

(* The number that an empty slice has as its pointer: an address that is aligned
   for an [element], and not null. *)
let aligned_address (element : Core.slot) : Core.constant =
  match element.alignment with
  | Own | Less _ -> Align_of element.ty
  | More bytes -> size bytes

let rec static st (into : Core.ty) : Typed.constant -> Core.static = function
  | Int_value { ty; value } -> Constant (Integer_value { ty; value })
  | Floating_value { ty; value } -> Constant (Floating_value { ty; value })
  | Bool_value b -> Constant (Bool_value b)
  | Null_value t -> Constant (Null (ty t))
  | Function_address { symbol; ty = t } ->
      Constant (pointer_to_function st symbol) |> converted (ty t)
  | Address a -> address st a |> aligned_as (Core_type.pointee into)
  | Text_value { element; units; ty = t } ->
      Constant (Text { element; units }) |> converted (ty t)
  | Array_value values ->
      constant_array st (Core_type.array_element into) (Iarray.of_list values)
  | Zero_value -> Constant (Zero into)
  | Slice_value { element; elements; length } ->
      let element = slot element in
      let pointer = first_of st element elements in
      let length : Core.static = Constant (size length) in
      Aggregate (Build.slice ~element ~pointer ~length)
  | Struct_value values ->
      let id = adt_id into in
      let value_of (_, ({ slot; _ } : Ty.member)) =
        static st (ty (Ty.drop_outer_restrict slot.ty))
      in
      let values = List.map2 value_of (members st id) values in
      Aggregate (Make_struct (into, values))
  | Union_value { member = m; value } ->
      let id = adt_id into in
      let value =
        static st
          (Core_type.drop_outer_restrict (adt_member_slot st id m).ty)
          value
      in
      Aggregate (Make_union { id; member = member m; value })
  | Case_value { union = id; case; payload } ->
      let tag = tag_of st (Enum_union id) in
      let value_of =
        static st
          (Core_type.drop_outer_restrict (adt_member_slot st id case).ty)
      in
      let none : Core.static = Constant nothing in
      let payload = Option.fold ~none ~some:value_of payload in
      Aggregate (Make_case { id; case = member case; tag; payload })

and constant_array st element values : Core.static =
  Aggregate
    (Make_array { element; values = Iarray.map (static st element) values })

(* The pointer to the first element of a slice:

   {v
     { 4, 5 }     &%0[0], of an array that becomes a variable of its own
     {}           (int* )alignof(int), as there is nothing to point to
     xs[1..]      &xs[1]
     "hi"         the text, which lasts as long as the program
   v} *)
and first_of st (element : Core.slot) : Typed.elements -> Core.static = function
  | Unnamed values when Iarray.length values = 0 ->
      Cast (Core_type.pointer_to element, Constant (aligned_address element))
  | Unnamed values ->
      let value =
        constant_array st (Core_type.drop_outer_restrict element.ty) values
      in
      let length = Iarray.length values in
      let held = { element with ty = Array { element = element.ty; length } } in
      let root : Core.static_root =
        Variable { global = new_array st held value; slot = held }
      in
      Address_of { root; projections = [ Element (index 0) ]; slot = element }
  | Starting_at first -> address st first |> aligned_as element
  | Text_units units -> (
      match element.ty with
      | Integer character ->
          Constant (Text { element = character; units })
          |> converted (Core_type.pointer_to element)
      | _ -> failwith "text of what is not a character")

let case_value : Typed.constant -> Core.constant = function
  | Int_value { ty; value } -> Integer_value { ty; value }
  | Bool_value b -> Bool_value b
  | Floating_value _ | Null_value _ | Function_address _ | Address _
  | Text_value _ | Array_value _ | Zero_value | Slice_value _ | Struct_value _
  | Union_value _ | Case_value _ ->
      failwith "a case that is not a number or a `bool`"
