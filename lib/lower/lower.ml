module Build = Core_build
module Symbols = Symbol.Map
open Build

type values = Interface.value Symbols.t

type state = {
  module_ : Symbol.Module_id.t;
  next_index : int ref;  (** of a symbol *)
  values : values;
  lines : Source.Lines.t;
  supply : Build.supply;
      (** for the part of the source that is being lowered *)
  locals : Core.local Symbols.t ref;
  structs : Ty.structs;
  used : values ref;  (** the top-level names used so far *)
  arrays : Core.variable list ref;
      (** what the slices in the values of variables point to, the last first *)
}

type sequence =
  | In_array of { array : Core.place; length : int }
  | In_slice of Core.place
  | At_pointer of Core.place  (** which has no length *)

let rec ty : Ty.t -> Core.ty = function
  | Integer ty | Enum { underlying = ty; _ } -> Integer ty
  | Floating ty -> Floating ty
  | Bool -> Bool
  | Nullptr -> Core_type.pointer_to (Core_type.unqualified Void)
  | Pointer { pointee = Function called; _ } ->
      Function_pointer (signature called)
  | Pointer { pointee; access; aliasing } ->
      Pointer { pointee = ty pointee; access; aliasing }
  | Optional (Pointer _ as pointer) -> ty pointer
  | Optional _ -> failwith "an optional that is not a pointer"
  | Struct id | Union id | Enum_union id -> Adt id
  | Array { element; length } -> Array { element = ty element; length }
  | Slice { element; access } -> Slice { element = ty element; access }
  | Function _ -> failwith "a value of a function type"
  | Void -> Void
  | Abstract symbol -> Abstract symbol
  | Error -> failwith "a type that was reported reached Lower"

and slot ({ ty = t; access } : Ty.slot) : Core.slot = { ty = ty t; access }

and signature ({ params; result; is_variadic } : Ty.signature) : Core.signature
    =
  { params = List.map ty params; result = ty result; is_variadic }

let position st (span : Source.Span.t) =
  Source.Lines.position st.lines span.start

let within st span = { st with supply = Build.within st.supply span }

let bind st symbol slot =
  let local = Build.local st.supply (Some (Symbol.name symbol)) slot in
  st.locals := Symbols.add symbol local !(st.locals);
  local

let global_of symbol (value : Interface.value) : Core.global =
  match value.linkage with
  | Native -> Native symbol
  | C_symbol -> C_symbol (Symbol.name symbol)
  | C_header { name; params; _ } -> (
      match value.kind with
      | Function _ -> Header_function { name; param_types_in_c = params }
      | Variable held | Expression { slot = held; gives = Place } ->
          Header_variable { name; slot = slot held }
      | Expression { gives = Value; _ } -> Header_macro name
      | Constant _ -> failwith "a constant has no symbol")

let use st symbol =
  match Symbols.find_opt symbol st.values with
  | None -> failwith "a symbol with no declaration"
  | Some value ->
      st.used := Symbols.add symbol value !(st.used);
      value

let global st symbol = global_of symbol (use st symbol)

let pointer_to_function st symbol : Core.constant =
  let value = use st symbol in
  match value.kind with
  | Function called ->
      Function { global = global_of symbol value; signature = signature called }
  | Variable _ | Constant _ | Expression _ ->
      failwith "a pointer to what is not a function"

(* A macro that stands for an expression is a function to [Check], which gives
   its value, or a pointer to its place. *)
let call_by_name st symbol args result : Core.stmt_kind =
  let value = use st symbol in
  match (value.kind, args) with
  | Expression { slot = held; gives = Place }, [] ->
      let root : Core.root =
        Global { global = global_of symbol value; slot = slot held }
      in
      let address : Core.rvalue = Address_of { root; projections = [] } in
      let local =
        match result with
        | Some local -> local
        | None -> temporary st.supply (Core_type.of_rvalue address)
      in
      Declare (local, Some address)
  | Expression { slot; gives = Value }, [] ->
      let signature = signature (Interface.evaluating slot Value) in
      let callee : Core.operand =
        Constant (Function { global = global_of symbol value; signature })
      in
      Call { result; callee; args }
  | Expression _, _ :: _ -> failwith "arguments for an expression of C's"
  | (Function _ | Variable _ | Constant _), _ ->
      Call { result; callee = Constant (pointer_to_function st symbol); args }

(* A module's variable, and what it holds. *)
let global_variable st symbol =
  match use st symbol with
  | { kind = Variable held; _ } as value -> (global_of symbol value, slot held)
  | { kind = Function _ | Constant _ | Expression _; _ } ->
      failwith "the place of what is not a variable"

let variable_place st symbol : Core.place =
  match Symbols.find_opt symbol !(st.locals) with
  | Some local -> place_of_local local
  | None ->
      let global, slot = global_variable st symbol in
      { root = Global { global; slot }; projections = [] }

let member
    ({ index; name; is_bit_field; range = _; is_unaligned = _ } : Typed.member)
    : Core.member =
  { index; name; is_bit_field }

(* What a member holds, or the payload of a case. *)
let adt_member_slot st id ({ index; _ } : Typed.member) =
  let member : Ty.member = List.nth (Ty.all_members st.structs id) index in
  slot member.slot

let member_slot st (outer : Core.ty) m =
  match outer with
  | Adt id -> adt_member_slot st id m
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Abstract _ | Array _ | Slice _ ->
      failwith "a member of another type"

let member_projection st outer m : Core.projection =
  Member { member = member m; slot = member_slot st outer m }

let member_place st place m =
  project place [ member_projection st (Core_type.of_place place).ty m ]

(* The type of the tag of an enum union. *)
let tag_of st (t : Ty.t) =
  match t with
  | Enum_union id -> (
      match Ty.Body_id.Map.find_opt id st.structs with
      | Some (Cases { tag; _ }) -> tag
      | Some (Members _ | Alternatives _) | None ->
          failwith "an enum union with no cases")
  | _ -> failwith "the tag of another type"

let use operand : Core.rvalue = Use operand
let constant_value value : Core.rvalue = Use (Constant value)

(* A value whose parts are values that are inside others. *)
let rec laid_out st values : Typed.layout -> Core.rvalue Build.t = function
  | Value_at index -> pure (use values.(index))
  | Struct_of (id, parts) ->
      let+ parts = all (List.map (laid_out_part st values) parts) in
      Core.Aggregate (Make_struct (Adt id, parts))
  | Union_of (id, inside, part) ->
      let+ value = laid_out_part st values part in
      Core.Aggregate (Make_union { id; member = member inside; value })
  | Array_of (element, parts) ->
      let+ values = all (List.map (laid_out_part st values) parts) in
      Core.Aggregate (Make_array { element = ty element; values })

and laid_out_part st values part =
  let* value = laid_out st values part in
  Build.operand st.supply value

(* Expressions *)

let constant_size length : Core.constant =
  Integer_value { ty = Integer.size; value = Z.of_int length }

let constant_index index : Core.index =
  Index_constant { ty = Integer.size; value = Z.of_int index }

let slice_element : Ty.t -> Ty.slot = function
  | Slice slice -> Ty.element slice
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Error ->
      failwith "the elements of what is not a slice"

let array_length : Ty.t -> int = function
  | Array { length; _ } -> length
  | Slice _ | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _
  | Nullptr | Function _ | Enum _ | Struct _ | Union _ | Enum_union _
  | Abstract _ | Error ->
      failwith "the length of another type"

let nothing : Core.constant = Zero Void

(* A `volatile` read is an effect, which happens once and in order. *)
let read st place : Ty.volatility -> Core.operand Build.t = function
  | Stable -> pure (Core.Load place)
  | Volatile ->
      let ty = Core_type.drop_outer_restrict (Core_type.of_place place).ty in
      let local = temporary st.supply ty in
      let+ () = emit st.supply (Read_volatile (local, place)) in
      Core.Load (place_of_local local)

let write st place value : Ty.volatility -> unit Build.t = function
  | Stable -> emit st.supply (Assign (place, value))
  | Volatile ->
      let* value = Build.operand st.supply value in
      emit st.supply (Write_volatile (place, value))

let zero : Core.ty -> Core.constant = function
  | Integer ty -> Integer_value { ty; value = Z.zero }
  | Floating ty -> Floating_value { ty; value = Floating.zero }
  | (Pointer _ | Function_pointer _) as ty -> Null ty
  | Void | Bool | Adt _ | Abstract _ | Array _ | Slice _ ->
      failwith "the zero of another type"

let is_not_zero value : Core.rvalue =
  Compare (Ne, value, Constant (zero (Core_type.of_operand value)))

let truth st value =
  match Core_type.of_rvalue value with
  | Bool -> pure value
  | Integer _ | Floating _ | Pointer _ | Void | Function_pointer _ | Adt _
  | Abstract _ | Array _ | Slice _ ->
      let+ value = Build.operand st.supply value in
      is_not_zero value

let integer_type : Ty.t -> Integer.t = function
  | Integer ty | Enum { underlying = ty; _ } -> ty
  | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Function _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ | Error
    ->
      failwith "an integer of another type"

let integer (t : Ty.t) value = Core.Integer_value { ty = integer_type t; value }

let floating_type : Ty.t -> Floating.t = function
  | Floating ty -> ty
  | Integer _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Function _
  | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _
  | Error ->
      failwith "a floating number of another type"

let floating (t : Ty.t) value =
  Core.Floating_value { ty = floating_type t; value }

let one (t : Ty.t) =
  match t with Floating _ -> floating t Floating.one | _ -> integer t Z.one

(* A pointer or an integer as one of another type. One slice is another struct
   than one of other elements, so it is made again. *)
let retyped st into value =
  let* value = Build.operand st.supply value in
  match (into : Core.ty) with
  | Slice _ ->
      let element = Core_type.slice_element into in
      let* slice = Build.place st.supply value in
      let+ pointer =
        Build.operand st.supply
          (Cast (Core_type.pointer_to element, Load (Build.slice_pointer slice)))
      in
      let length = Core.Load (Build.slice_length slice) in
      Core.Aggregate (Build.slice ~element ~pointer ~length)
  | _ -> pure (Core.Cast (into, value))

(* The type can have a `const` that is on a local, which Core leaves out. *)
let address_of st place ~as_ =
  let address : Core.rvalue = Address_of place in
  if Core_type.of_rvalue address = as_ then pure address
  else retyped st as_ address

let pointer_to st place ~element =
  let* address = address_of st place ~as_:(Core_type.pointer_to element) in
  Build.operand st.supply address

(* C's cast from one type to another. *)
let convert st (from : Ty.t) (into : Ty.t) value ~at =
  if ty from = ty into then pure value
  else
    match (from, into) with
    | Floating from, (Integer into | Enum { underlying = into; _ }) ->
        let+ value = Build.operand st.supply value in
        Core.Floating_to_integer { from; into; value; at = position st at }
    | _, Bool ->
        let+ value = Build.operand st.supply value in
        is_not_zero value
    | _ -> retyped st (ty into) value

let in_range st (t : Ty.t) range value ~at =
  Core.In_range { ty = integer_type t; value; range; at = position st at }

(* A result that is stored where it was read, as the type that is there. *)
let stored st (target : Typed.place) t ~computed_in result ~at =
  let* value = convert st computed_in t result ~at in
  match target with
  | Member (_, { range = Some range; _ }) ->
      let+ value = Build.operand st.supply value in
      in_range st t range value ~at
  | Member (_, { range = None; _ }) | Variable _ | Deref _ | Element _ ->
      pure value

let floating_operator op =
  match Floating.operator op with
  | Some op -> op
  | None -> failwith "an operator that is only for integers"

let arith st (t : Ty.t) op lhs rhs ~at : Core.rvalue =
  match t with
  | Floating _ ->
      Floating_arith
        { op = floating_operator op; ty = floating_type t; lhs; rhs }
  | _ -> Arith { op; ty = integer_type t; lhs; rhs; at = position st at }

let negate st (t : Ty.t) value ~at : Core.rvalue =
  match t with
  | Floating _ -> Floating_negate value
  | _ -> arith st t Sub (Constant (integer t Z.zero)) value ~at

let text (t : Ty.t) units : Core.rvalue =
  match t with
  | Pointer { pointee = Integer element; _ } ->
      constant_value (Text { element; units })
  | Slice ({ element = Integer element; _ } as slice) ->
      Aggregate
        (Build.slice
           ~element:(slot (Ty.element slice))
           ~pointer:(Core.Constant (Text { element; units }))
           ~length:(Core.Constant (constant_size (List.length units))))
  | _ -> failwith "a string literal of another type"

(* The values of variables *)

let new_symbol st name =
  let index = !(st.next_index) in
  st.next_index := index + 1;
  Symbol.make st.module_ ~index name

let address_of_variable global slot : Core.static =
  Address_of { root = Variable { global; slot }; projections = [] }

(* The address of a variable for an array that the program gives no name. Its own
   name is a number, which no name in a program is. *)
let new_array st slot value =
  let symbol = new_symbol st (string_of_int (Build.fresh st.supply)) in
  let span = Build.span st.supply in
  st.arrays := { symbol; slot; value; span } :: !(st.arrays);
  address_of_variable (Native symbol) slot

(* The address of what the projection leads to from what is at this one. *)
let part_of (address : Core.static) projection : Core.static =
  match address with
  | Address_of { root; projections } ->
      Address_of { root; projections = projections @ [ projection ] }
  | Cast _ ->
      Address_of { root = Variable_at address; projections = [ projection ] }
  | Constant _ | Aggregate _ -> failwith "a part of what is not an address"

let address st ({ variable; path } : Typed.address) : Core.static =
  let step (address : Core.static) : Typed.step -> Core.static = function
    | To_member m ->
        let outer = Core_type.pointee (Core_type.of_static address) in
        part_of address (member_projection st outer.ty m)
    | To_element index -> part_of address (Element (constant_index index))
    | As held -> Cast (Core_type.pointer_to (slot held), address)
  in
  let global, slot = global_variable st variable in
  let whole = address_of_variable global slot in
  List.fold ~init:whole step path

let converted into value : Core.static =
  if Core_type.of_static value = into then value else Cast (into, value)

let adt_id : Core.ty -> Symbol.Body_id.t = function
  | Adt id -> id
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Abstract _ | Array _ | Slice _ ->
      failwith "the members of another type"

let rec constant st (into : Core.ty) : Typed.constant -> Core.static = function
  | Int_value { ty; value } -> Constant (Integer_value { ty; value })
  | Floating_value { ty; value } -> Constant (Floating_value { ty; value })
  | Bool_value b -> Constant (Bool_value b)
  | Null_value t -> Constant (Null (ty t))
  | Function_address { symbol; ty = t } ->
      Constant (pointer_to_function st symbol) |> converted (ty t)
  | Address a -> address st a
  | Text_value { element; units; ty = t } ->
      Constant (Text { element; units }) |> converted (ty t)
  | Array_value values ->
      constant_array st (Core_type.array_element into) values
  | Zero_value -> Constant (Zero into)
  | Slice_value { element; elements; length } ->
      let element = slot element in
      let pointer = first_of st element elements in
      let length : Core.static = Constant (constant_size length) in
      Aggregate (Build.slice ~element ~pointer ~length)
  | Struct_value values ->
      let id = adt_id into in
      let value_of (_, ({ slot; _ } : Ty.member)) =
        constant st (ty (Ty.drop_outer_restrict slot.ty))
      in
      let values = List.map2 value_of (Ty.members st.structs id) values in
      Aggregate (Make_struct (into, values))
  | Union_value { member = m; value } ->
      let id = adt_id into in
      let value =
        constant st
          (Core_type.drop_outer_restrict (adt_member_slot st id m).ty)
          value
      in
      Aggregate (Make_union { id; member = member m; value })
  | Case_value { union = id; case; payload } ->
      let tag = tag_of st (Enum_union id) in
      let value_of =
        constant st
          (Core_type.drop_outer_restrict (adt_member_slot st id case).ty)
      in
      let none : Core.static = Constant nothing in
      let payload = Option.fold ~none ~some:value_of payload in
      Aggregate (Make_case { id; case = member case; tag; payload })

and constant_array st element values : Core.static =
  Aggregate
    (Make_array { element; values = List.map (constant st element) values })

(* What a slice points to. *)
and first_of st (element : Core.slot) : Typed.elements -> Core.static = function
  | Unnamed [] ->
      Cast (Core_type.pointer_to element, Constant (Align_of element.ty))
  | Unnamed values ->
      let value =
        constant_array st (Core_type.drop_outer_restrict element.ty) values
      in
      let length = List.length values in
      let held = { element with ty = Array { element = element.ty; length } } in
      let array = new_array st held value in
      part_of array (Element (constant_index 0))
  | Starting_at first -> address st first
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

let check st kind (t : Ty.t) value ~limit ~at : Core.rvalue =
  Check_position
    { kind; ty = integer_type t; value; limit; at = position st at }

(* Elements *)

let sequence_length : sequence -> Core.operand option = function
  | In_array { length; _ } -> Some (Constant (constant_size length))
  | In_slice slice -> Some (Load (Build.slice_length slice))
  | At_pointer _ -> None

let element_place sequence index =
  match sequence with
  | In_array { array; _ } -> project array [ Element index ]
  | In_slice slice ->
      project (Build.slice_pointer slice) [ Deref_element index ]
  | At_pointer pointer -> project pointer [ Deref_element index ]

(* The same elements, whatever is written later. *)
let hold_sequence st sequence =
  let held place =
    let* value = hold st.supply (Load place) in
    Build.place st.supply value
  in
  match sequence with
  | In_array { array; length } ->
      let+ array = hold_place st.supply array in
      In_array { array; length }
  | In_slice slice ->
      let+ slice = held slice in
      In_slice slice
  | At_pointer pointer ->
      let+ pointer = held pointer in
      At_pointer pointer

(* Optional pointers are pointers here, and a null is of every type. *)
let coerce st from into (value : Core.rvalue) =
  match value with
  | Use (Constant (Null _)) -> pure (constant_value (Null (ty into)))
  | _ when ty from = ty into -> pure value
  | _ -> retyped st (ty into) value

let made st kind : Core.stmt = Build.stmt st.supply kind

(* Statements that go to [failed] where the check fails, and what does it. *)
let or_fail st failed search failure ~at : Core.stmt list =
  [
    made st (Labeled (failed, [ made st search ]));
    made st (Fail { failure; at = position st at });
  ]

(* Only the selected side is evaluated. *)
let select st condition ~then_ ~else_ =
  let* condition = condition in
  let* condition = Build.operand st.supply condition in
  let result = temporary st.supply (Core_type.of_rvalue (value then_)) in
  let place = place_of_local result in
  let side value =
    let* value = value in
    emit st.supply (Assign (place, value))
  in
  let* () = emit st.supply (Declare (result, None)) in
  let+ () = if_ st.supply condition ~then_:(side then_) ~else_:(side else_) in
  use (Load place)

let rec rvalue st (e : Typed.expr) : Core.rvalue Build.t =
  let st = within st e.span in
  match (e.ty, e.kind) with
  | Void, (Call _ | Convert _ | Conditional _) ->
      let+ () = effects st e in
      constant_value nothing
  | _ -> used st e

and operand st (e : Typed.expr) =
  let st = within st e.span in
  let* value = rvalue st e in
  Build.operand st.supply value

(* Where the value of an expression is, which can be a temporary. *)
and place_of st e =
  let* value = operand st e in
  Build.place st.supply value

and used st (e : Typed.expr) =
  match e.kind with
  | Int value -> pure (constant_value (integer e.ty value))
  | Floating value -> pure (constant_value (floating e.ty value))
  | Bool b -> pure (constant_value (Bool_value b))
  | Null -> pure (constant_value (Null (ty e.ty)))
  | Function symbol -> pure (constant_value (pointer_to_function st symbol))
  | Text units -> pure (text e.ty units)
  | Load { place = p; slot = { access = { volatility; _ }; _ } } ->
      let* place = place st p in
      let+ value = read st place volatility in
      use value
  | Address_of p ->
      let* place = place st p in
      address_of st place ~as_:(ty e.ty)
  | Member_of { value; member = m } ->
      let+ outer = place_of st value in
      use (Load (member_place st outer m))
  | Members { values; layout } -> make_members st values layout
  | Case_of { case; payload } -> make_case st e.ty case payload
  | Zeroes -> pure (constant_value (Zero (ty e.ty)))
  | Slice_literal { values; elements } ->
      slice_literal st values elements ~element:(slice_element e.ty)
  | Element_of { array; index; at } -> element_of st array index ~at
  | Part { base; low; high; at } -> part st e.ty base low high ~at
  | Length_of slice -> part_of_slice st slice Build.slice_length
  | Pointer_of slice -> part_of_slice st slice Build.slice_pointer
  | Coerce inner ->
      let* value = rvalue st inner in
      coerce st inner.ty e.ty value
  | Negate { operand = inner; at } ->
      let+ value = operand st inner in
      negate st e.ty value ~at
  | Bit_not inner ->
      let+ value = operand st inner in
      Core.Bit_not (integer_type e.ty, value)
  | Convert { value; at } ->
      let* converted = rvalue st value in
      convert st value.ty e.ty converted ~at
  | In_range { value; range; at } ->
      let+ value = operand st value in
      in_range st e.ty range value ~at
  | To_enum { value; enumerators; at } -> to_enum st e.ty value enumerators ~at
  | Not inner ->
      let+ value = condition st inner in
      Core.Not value
  | Arith { op; lhs; rhs; at } -> binary st lhs rhs (arith st e.ty op ~at)
  | Compare { op; lhs; rhs } ->
      binary st lhs rhs (fun a b -> Core.Compare (op, a, b))
  | And (a, b) ->
      let a = truth_of st a in
      let b = truth_of st b in
      select st a ~then_:b ~else_:(pure (constant_value (Bool_value false)))
  | Or (a, b) ->
      let a = truth_of st a in
      let b = truth_of st b in
      select st a ~then_:(pure (constant_value (Bool_value true))) ~else_:b
  | Conditional { condition; then_; else_ } ->
      let condition = truth_of st condition in
      let then_ = rvalue st then_ in
      let else_ = rvalue st else_ in
      select st condition ~then_ ~else_
  | Assert_present { pointer; at } ->
      let+ value = operand st pointer in
      Core.Assert_present
        { ty = ty pointer.ty; pointer = value; at = position st at }
  | Default { value; default } ->
      let* value = operand st value in
      select st
        (pure (is_not_zero value))
        ~then_:(pure (use value))
        ~else_:(rvalue st default)
  | Step { target; direction; value; at } ->
      step st e.ty target direction value ~at
  | Call { callee; args } ->
      let* call = call st callee args in
      let result = temporary st.supply (ty e.ty) in
      let+ () = emit st.supply (call (Some result)) in
      use (Load (place_of_local result))
  | Invalid -> failwith "an expression that was reported reached Lower"

and place st : Typed.place -> Core.place Build.t = function
  | Variable symbol -> pure (variable_place st symbol)
  | Deref pointer ->
      let+ pointer = place_of st pointer in
      project pointer [ Deref ]
  | Member (outer, m) ->
      let+ outer = place st outer in
      member_place st outer m
  | Element { base; index; at } -> element st base index ~at

and element st base (index : Typed.expr) ~at =
  let sequence = sequence st base in
  let i = operand st index in
  let* sequence = before ~later:i (hold_sequence st) sequence in
  let* i = i in
  let* i =
    match sequence_length sequence with
    | None -> pure i
    | Some limit ->
        Build.operand st.supply (check st Index index.ty i ~limit ~at)
  in
  let+ i = Build.index st.supply i in
  element_place sequence i

and sequence st : Typed.sequence -> sequence Build.t = function
  | In_array { place = p; length } ->
      let+ array = place st p in
      In_array { array; length }
  | In_slice slice ->
      let+ slice = place_of st slice in
      In_slice slice
  | At_pointer pointer ->
      let+ pointer = place_of st pointer in
      At_pointer pointer

(* An element of an array that is not in a place, which is put in one. *)
and element_of st (array : Typed.expr) index ~at =
  let* value = rvalue st array in
  let* local = declare st.supply value in
  let* i = operand st index in
  let limit : Core.operand = Constant (constant_size (array_length array.ty)) in
  let* i = Build.operand st.supply (check st Index index.ty i ~limit ~at) in
  let+ i = Build.index st.supply i in
  use (Load (project (place_of_local local) [ Element i ]))

and part_of_slice st slice part =
  let+ slice = place_of st slice in
  use (Load (part slice))

(* The end is checked against the length, then the start against the end. *)
and part st t base low high ~at =
  let supply = st.supply in
  let bound = function
    | None -> pure None
    | Some (e : Typed.expr) ->
        let+ value = operand st e in
        Some (e.ty, value)
  in
  let hold_bound = function
    | None -> pure None
    | Some (ty, value) ->
        let+ value = hold supply value in
        Some (ty, value)
  in
  let checked kind bound ~limit ~default =
    match bound with
    | None -> pure default
    | Some (ty, value) ->
        Build.operand supply (check st kind ty value ~limit ~at)
  in
  let sequence = sequence st base in
  let low = bound low in
  let high = bound high in
  let bounds =
    let* low = before ~later:high hold_bound low in
    let+ high = high in
    (low, high)
  in
  let* sequence = before ~later:bounds (hold_sequence st) sequence in
  let* low, high = bounds in
  let length =
    match sequence_length sequence with
    | Some length -> length
    | None -> failwith "a slice of what has no length"
  in
  let* high_end = checked Slice_end high ~limit:length ~default:length in
  let* start =
    let default : Core.operand = Constant (constant_size 0) in
    checked Slice_start low ~limit:high_end ~default
  in
  let* length =
    match low with
    | None -> pure high_end
    | Some _ ->
        Build.operand supply
          (Arith
             {
               op = Sub;
               ty = Integer.size;
               lhs = high_end;
               rhs = start;
               at = position st at;
             })
  in
  let* start = Build.index supply start in
  let element = slot (slice_element t) in
  let+ pointer = pointer_to st (element_place sequence start) ~element in
  Core.Aggregate (Build.slice ~element ~pointer ~length)

and operands st list = in_order st.supply (List.map (operand st) list)

and to_enum st into (inner : Typed.expr) enumerators ~at =
  let from = integer_type inner.ty in
  let* value = operand st inner in
  let found = label st.supply in
  let failed = label st.supply in
  let constants =
    enumerators
    |> List.map (fun ({ value; _ } : Ty.enumerator) -> value)
    |> List.filter (Integer.fits from)
    |> List.sort_uniq Z.compare
    |> List.map (fun value -> Core.Integer_value { ty = from; value })
  in
  let cases =
    match constants with [] -> [] | _ :: _ -> [ (constants, found) ]
  in
  let search = Core.Switch { value; cases; default = failed } in
  let+ () =
    emit st.supply (Labeled (found, or_fail st failed search No_enumerator ~at))
  in
  Core.Cast (ty into, value)

(* The array is declared apart from its value, so that [hoisted] finds it. *)
and slice_literal st values elements ~element:held =
  let element = slot held in
  let length : Core.operand = Constant (constant_size (List.length elements)) in
  match elements with
  | [] ->
      let+ pointer =
        Build.operand st.supply
          (Cast (Core_type.pointer_to element, Constant (Align_of element.ty)))
      in
      Core.Aggregate (Build.slice ~element ~pointer ~length)
  | _ :: _ ->
      let* array =
        make_members st values
          (Array_of (Ty.drop_outer_restrict held.ty, elements))
      in
      let local = temporary st.supply (Core_type.of_rvalue array) in
      let place = place_of_local local in
      let* () = emit st.supply (Declare (local, None)) in
      let* () = emit st.supply (Assign (place, array)) in
      let first = project place [ Element (constant_index 0) ] in
      let+ pointer = pointer_to st first ~element in
      Core.Aggregate (Build.slice ~element ~pointer ~length)

and make_members st values layout =
  let* values = operands st values in
  laid_out st (Array.of_list values) layout

and make_case st t case payload =
  let id =
    match t with
    | Enum_union id -> id
    | _ -> failwith "a case of what is not an enum union"
  in
  let+ payload =
    match payload with
    | None -> pure (Core.Constant nothing)
    | Some payload -> operand st payload
  in
  Core.Aggregate
    (Make_case { id; case = member case; tag = tag_of st t; payload })

and binary st a b f =
  let a = operand st a in
  let b = operand st b in
  let* a = before ~later:b (hold st.supply) a in
  let+ b = b in
  f a b

and truth_of st (e : Typed.expr) =
  let st = within st e.span in
  let* value = rvalue st e in
  truth st value

and condition st (e : Typed.expr) =
  let st = within st e.span in
  let* value = truth_of st e in
  Build.operand st.supply value

(* What `++` or `--` stores, given what was there. *)
and stepped st t (target : Typed.place) direction old ~at =
  let op : Operator.arith =
    match direction with Typed.Up -> Add | Down -> Sub
  in
  let computed_in = Ty.promoted t in
  let* old = convert st t computed_in (use old) ~at in
  let* old = Build.operand st.supply old in
  let result = arith st computed_in op old (Constant (one computed_in)) ~at in
  stored st target t ~computed_in result ~at

(* Its value is what was there or what is stored, and the place is not read
   again for either. *)
and step st t
    ({ place = target; slot = { access = { volatility; _ }; _ } } :
      Typed.accessed) direction value ~at =
  let* place = place st target in
  let* old = read st place volatility in
  match value with
  | Before ->
      let* old = hold st.supply old in
      let* changed = stepped st t target direction old ~at in
      let+ () = write st place changed volatility in
      use old
  | After ->
      let* changed = stepped st t target direction old ~at in
      let* changed = Build.operand st.supply changed in
      let+ () = write st place (use changed) volatility in
      use changed

(* The function is found before the arguments, and called after them. The call
   is still to be given the local for its result. *)
and call st (callee : Typed.expr) args =
  match callee.kind with
  | Function symbol ->
      let+ args = operands st args in
      call_by_name st symbol args
  | _ -> (
      let+ values = operands st (callee :: args) in
      match values with
      | pointer :: args ->
          fun result -> Core.Call { result; callee = pointer; args }
      | [] -> failwith "a call of nothing")

(* An expression whose value is not used, which may have none. *)
and effects st (e : Typed.expr) : unit Build.t =
  let st = within st e.span in
  match (e.ty, e.kind) with
  | _, Call { callee; args } ->
      let* call = call st callee args in
      emit st.supply (call None)
  | Void, Convert { value; _ } -> effects st value
  | Void, Conditional { condition = c; then_; else_ } ->
      let* c = condition st c in
      let then_ = effects st then_ in
      let else_ = effects st else_ in
      if_ st.supply c ~then_ ~else_
  | t, Step { target; direction; at; value = _ } ->
      let { place = p; slot = { access = { volatility; _ }; _ } } :
          Typed.accessed =
        target
      in
      let* place = place st p in
      let* old = read st place volatility in
      let* changed = stepped st t p direction old ~at in
      write st place changed volatility
  | _ ->
      (* It is still computed, as that can fail. *)
      let+ _ = operand st e in
      ()

(* Statements *)

(* A variable is in scope in its own initializer, so it is declared before an
   initializer that has it. It is not `const` in Core, as it is then assigned
   its first value: `Check` has seen to it that nothing else is. *)
let local st ({ symbol; slot = held; initializer_; span } : Typed.local) =
  let st = within st span in
  let { ty; access } : Core.slot = slot held in
  let local =
    bind st symbol { ty; access = { access with constness = Mutable } }
  in
  let* () = emit st.supply (Declare (local, None)) in
  match initializer_ with
  | None -> pure ()
  | Some e ->
      let* value = rvalue st e in
      write st (place_of_local local) value access.volatility

let locals st list =
  let+ _ = all (List.map (local st) list) in
  ()

(* The condition of a header, after what the header declares. *)
let header st ({ declared; condition = c } : Typed.header) =
  let* () = locals st declared in
  condition st c

type union = {
  at : Core.place;  (** where it is, which a case can have a pointer into *)
  read_from : Core.place;
      (** what has its tag and payload: the same, or a copy if it is `volatile`,
          so that it is read once *)
}

type switched_on = {
  selector : Core.operand;
  union : union option;  (** what it is on, if that is an enum union *)
}

(* An enum union that is in no place is put in one. *)
let locate_union st (e : Typed.expr) =
  match e.kind with
  | Load { place = p; slot = { access = { volatility; _ }; _ } } -> (
      let* at = place st p in
      let* at = hold_place st.supply at in
      match volatility with
      | Stable -> pure { at; read_from = at }
      | Volatile ->
          let* copy = read st at volatility in
          let+ read_from = Build.place st.supply copy in
          { at; read_from })
  | _ ->
      let+ at = place_of st e in
      { at; read_from = at }

(* A `switch` is on the value itself, or on the tag of an enum union. *)
let switched st ({ declared; condition = on } : Typed.header) =
  let* () = locals st declared in
  match on.ty with
  | Enum_union _ ->
      let+ union = locate_union st on in
      let tag = Core.Tag (tag_of st on.ty) in
      { selector = Load (project union.read_from [ tag ]); union = Some union }
  | _ ->
      let+ selector = operand st on in
      { selector; union = None }

(* The place is found before the right side is evaluated. *)
let assign st
    ({ place = target; slot = { access = { volatility; _ }; _ } } :
      Typed.accessed) compound (value : Typed.expr) =
  let hold_target = hold_place st.supply in
  match (compound : Typed.compound option) with
  | None ->
      let place = place st target in
      let right = rvalue st value in
      let* place = before ~later:right hold_target place in
      let* right = right in
      write st place right volatility
  | Some { op; at; target_ty; computed_in } ->
      let place = place st target in
      let right = operand st value in
      let* place = before ~later:right hold_target place in
      let old =
        let* old = read st place volatility in
        let* old = convert st target_ty computed_in (use old) ~at in
        Build.operand st.supply old
      in
      let* old = before ~later:right (hold st.supply) old in
      let* right = right in
      let result = arith st computed_in op old right ~at in
      let* changed = stored st target target_ty ~computed_in result ~at in
      write st place changed volatility

(* Where `break` and `continue` lead. *)

module Labels = Map.Make (Int)

type exits = { leave : Core.label; continue : Core.label option }
(** [continue] is [None] for a `switch`. *)

let find (Typed.Label label) exits =
  match Labels.find_opt label exits with
  | Some found -> found
  | None -> failwith "a label that is not around its use"

let add (Typed.Label label) found exits = Labels.add label found exits

let continue label exits =
  match (find label exits).continue with
  | Some label -> label
  | None -> failwith "a `continue` of a `switch`"

let rec breaks label body = List.exists (stmt_breaks label) body

and stmt_breaks label ({ kind; _ } : Core.stmt) =
  match kind with
  | Break target -> target = label
  | Switch { cases; default; _ } ->
      default = label || List.exists (fun (_, target) -> target = label) cases
  | If { then_; else_; _ } -> breaks label then_ || breaks label else_
  | Loop { body; _ } | Labeled (_, body) | Block body -> breaks label body
  | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Call _ | Fail _
  | Return _ ->
      false

(* A block that can be left early, if anything in it does so. *)
let labeled st label body =
  if breaks label body then [ made st (Labeled (label, body)) ] else body

(* A temporary is not counted, as nothing points to one, except for the array of
   a slice literal. *)
let lasts ({ name; slot; _ } : Core.local) =
  match (name, slot.ty) with
  | Some _, _ | None, Array _ -> true
  | ( None,
      ( Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
      | Adt _ | Abstract _ | Slice _ ) ) ->
      false

let rec declares body = List.exists stmt_declares body

and stmt_declares ({ kind; _ } : Core.stmt) =
  match kind with
  | Declare (local, _)
  | Read_volatile (local, _)
  | Call { result = Some local; _ } ->
      lasts local
  | Labeled (_, body) -> declares body
  | Call { result = None; _ }
  | Assign _ | Write_volatile _ | If _ | Loop _ | Break _ | Switch _ | Fail _
  | Block _ | Return _ ->
      false

(* The statements of a function, a loop, an arm of an `if` or a block. A block at
   the end of them ends where they do, so it is not needed. *)
let scope body : Core.stmt list =
  match List.rev body with
  | { Core.kind = Block last; _ } :: before -> List.rev_append before last
  | _ -> body

(* A block, if anything is declared in it. Its only use is to say how long that
   lasts. *)
let block st body =
  let body = scope body in
  if declares body then [ made st (Block body) ] else body

(* Statements that end by leaving the block. *)
let leaving st label body : Core.stmt list =
  match List.rev body with
  | { Core.kind = Break _ | Return _; _ } :: _ -> body
  | _ -> body @ [ made st (Break label) ]

let leave_unless st label condition =
  stmts
    (let* condition = condition in
     if_ st.supply condition ~then_:(pure ())
       ~else_:(emit st.supply (Break label)))

type clause = {
  entry : Core.label;  (** of the block that the body comes after *)
  cases : Typed.case list;
  declared : Core.stmt list;  (** what lasts until the end of the `switch` *)
  body : Core.stmt list;
}
(** A clause of a `switch`. *)

let has_default { cases; _ } =
  List.exists
    (function Typed.Default -> true | Value _ | Case _ -> false)
    cases

let rec stmt st exits ({ kind; span } : Typed.stmt) : Core.stmt list =
  let st = within st span in
  match kind with
  | Local l -> Build.stmts (local st l)
  | Assign { target; compound; value } ->
      Build.stmts (assign st target compound value)
  | Expr e -> Build.stmts (effects st e)
  | Return { value = None; deferred } ->
      stmts st exits deferred @ [ made st (Return (Constant nothing)) ]
  | Return { value = Some e; deferred } -> return_value st exits e deferred
  | Block body -> block st (stmts st exits body)
  | If { header; then_; else_ } ->
      let leave = label st.supply in
      block st (labeled st leave (chain st exits leave header then_ else_))
  | While { label; header = h; body } ->
      let before leave = leave_unless st leave (header st h) in
      loop st exits label ~before ~body ~after:(fun _ -> [])
  | Do { label; body; condition = c } ->
      let after leave = leave_unless st leave (condition st c) in
      loop st exits label ~before:(fun _ -> []) ~body ~after
  | For { label; init; condition = c; step; body } ->
      let init = stmts st exits init in
      let before leave =
        match c with
        | None -> []
        | Some c -> leave_unless st leave (condition st c)
      in
      let after _ = stmts st exits step in
      block st (init @ loop st exits label ~before ~body ~after)
  | Loop { label; body } ->
      let nothing _ = [] in
      loop st exits label ~before:nothing ~body ~after:nothing
  | Switch { label; header = h; clauses; otherwise } ->
      [ switch st exits label h clauses otherwise ]
  | Break label -> [ made st (Break (find label exits).leave) ]
  | Continue label -> [ made st (Break (continue label exits)) ]
  | Invalid_stmt -> failwith "a statement that was reported reached Lower"

and stmts st exits list = List.concat_map (stmt st exits) list

(* An `if` and each `else if` after it come one after another in a block, which
   an arm leaves at its end. Inside one another, a long chain would be nested
   deeper than a C compiler takes. *)
and chain st exits leave h then_ else_ : Core.stmt list =
  let condition = header st h in
  let then_ = scope (stmts st exits then_) in
  let choose then_ else_ =
    Build.stmts
      (let* condition = condition in
       emit st.supply (If { condition; then_; else_ }))
  in
  match else_ with
  | [ { Typed.kind = If { header; then_ = next; else_ }; span } ] ->
      let rest = chain (within st span) exits leave header next else_ in
      choose (leaving st leave then_) [] @ rest
  | _ -> choose then_ (scope (stmts st exits else_))

(* What is deferred can change what the value was computed from. *)
and return_value st exits e deferred =
  let returned =
    let value = operand st e in
    let deferred = of_stmts (stmts st exits deferred) in
    let* value = before ~later:deferred (hold st.supply) value in
    let* () = deferred in
    emit st.supply (Return value)
  in
  Build.stmts returned

(* [before] and [after] are what each iteration does around the body, given the
   label that leaves the loop. A `continue` leaves the body alone. What they
   declare without a value is declared before the loop, so that an unnamed array
   lasts into the next iteration, as in C. *)
and loop st exits around ~before ~body ~after : Core.stmt list =
  let leave = label st.supply in
  let continue = label st.supply in
  let before_declared, before = hoisted (before leave) in
  let exits = add around { leave; continue = Some continue } exits in
  let body = labeled st continue (stmts st exits body) in
  let after_declared, after = hoisted (after leave) in
  before_declared @ after_declared
  @ [ made st (Loop { label = leave; body = scope (before @ body @ after) }) ]

(* Each clause has a block around the ones before it and the [Switch], and its
   body comes after that block:
   {v
     leave: { second: { first: { switch ... } body of first } body of second }
   v}
   What a body declares without a value is declared before them all, as it lasts
   until the end of the `switch` in C. *)
and switch st exits around h clauses otherwise : Core.stmt =
  let leave = label st.supply in
  let exits = add around { leave; continue = None } exits in
  let on = switched st h in
  let { selector; union } = value on in
  let first =
    Build.stmts
      (let+ _ = on in
       ())
  in
  let clauses =
    List.map
      (fun ({ cases; bound; body } : Typed.clause) ->
        let entry = label st.supply in
        let bound =
          Option.fold bound ~none:[] ~some:(fun bound ->
              Build.stmts (bind_payload st union bound))
        in
        let declared, body = hoisted (stmts st exits body) in
        { entry; cases; declared; body = block st (bound @ body) })
      clauses
  in
  let default, unmatched =
    match (List.find_opt has_default clauses, otherwise) with
    | Some { entry; _ }, _ -> (entry, None)
    | None, Nothing -> (leave, None)
    | None, Impossible at ->
        let unmatched = label st.supply in
        (unmatched, Some at)
  in
  let dispatch : Core.stmt_kind =
    Switch
      {
        value = selector;
        cases =
          clauses
          |> List.map (fun { entry; cases; _ } ->
              (constants st h.condition.ty cases, entry))
          |> List.filter (fun (constants, _) -> not (List.is_empty constants));
        default;
      }
  in
  let dispatched =
    match unmatched with
    | None -> [ made st dispatch ]
    | Some at -> or_fail st default dispatch No_case ~at
  in
  let enter inner { entry; body; _ } =
    made st (Labeled (entry, inner)) :: body
  in
  let declared = List.concat_map (fun { declared; _ } -> declared) clauses in
  made st
    (Labeled (leave, first @ declared @ List.fold ~init:dispatched enter clauses))

(* The variable for what the case holds, which its body starts with. *)
and bind_payload st union ({ symbol; case; ty = t; by } : Typed.bound) =
  let payload_of place = member_place st place case in
  let ty = ty t in
  let* value =
    match (union, by) with
    | Some { read_from; _ }, Copy -> pure (use (Load (payload_of read_from)))
    | Some { at; _ }, Pointer_to -> address_of st (payload_of at) ~as_:ty
    | None, _ -> failwith "a payload of what is not an enum union"
  in
  emit st.supply
    (Declare (bind st symbol (Core_type.unqualified ty), Some value))

and constants st t cases =
  cases
  |> List.filter_map (function
    | Typed.Value value -> Some (case_value value)
    | Case { index; _ } ->
        Some (Integer_value { ty = tag_of st t; value = Z.of_int index })
    | Default -> None)

(* Declarations *)

let param st ({ symbol; slot = held } : Typed.param) =
  let slot = slot held in
  match symbol with
  | Some symbol -> bind st symbol slot
  | None -> Build.local st.supply None slot

let function_ st
    ({ symbol; params; result; body; span; closing_brace } : Typed.fn) : Core.fn
    =
  ignore (global st symbol);
  let params = List.map (param st) params in
  let body = scope (stmts st Labels.empty body) in
  { symbol; params; result = ty result; body; span; closing_brace }

let variable st ({ symbol; value; span } : Typed.variable) : Core.variable =
  let _, slot = global_variable st symbol in
  {
    symbol;
    slot;
    value = constant st (Core_type.drop_outer_restrict slot.ty) value;
    span;
  }

module Body_id = Symbol.Body_id

let adt id (body : Ty.body) : Core.adt =
  let member_decl ({ name; slot = held; bits; is_unaligned = _ } : Ty.member) :
      Core.member_decl =
    match (bits, name) with
    | None, _ -> Whole (slot held)
    | Some { width; laid_out_as }, Some _ ->
        Bits { slot = { (slot held) with ty = ty laid_out_as }; width }
    | Some { width; laid_out_as }, None ->
        Padding { ty = ty laid_out_as; width }
  in
  let (body, packing) : Core.body * int option =
    match body with
    | Members { members; packing } ->
        (Struct (List.map member_decl members), packing)
    | Alternatives { members; packing } ->
        (Union (List.map member_decl members), packing)
    | Cases { tag; cases } ->
        let payloads =
          List.map (fun (case : Ty.member) -> slot case.slot) cases
        in
        (Enum_union { tag; payloads }, None)
  in
  { id; body; packing }

let declaration symbol (value : Interface.value) : Core.import =
  let global = global_of symbol value in
  match value.kind with
  | Variable held -> Import_variable (global, slot held)
  | Function called -> Import_function (global, signature called)
  | Constant _ | Expression _ -> failwith "a value that is linked against"

let import symbol (value : Interface.value) =
  match value.linkage with
  | C_header _ -> None
  | Native | C_symbol -> Some (declaration symbol value)

let import_array ({ symbol; slot; _ } : Core.variable) : Core.import =
  Import_variable (Native symbol, slot)

let header (value : Interface.value) =
  match value.linkage with
  | C_header entity -> Some entity
  | Native | C_symbol -> None

let run ~(interface : Interface.t) ~file ~text
    ({ module_; next_index; functions; variables; structs } : Typed.t) : Core.t
    =
  let lines = Source.Lines.of_text text in
  let counter = Build.counter () in
  let next_index = ref next_index in
  let locals = ref Symbols.empty in
  let used = ref Symbols.empty in
  let arrays = ref [] in
  let start span =
    {
      module_;
      next_index;
      values = interface.values;
      lines;
      supply = Build.supply counter span;
      locals;
      structs;
      used;
      arrays;
    }
  in
  let adts = Body_id.Map.mapi adt structs in
  let variables =
    List.map (fun (v : Typed.variable) -> variable (start v.span) v) variables
  in
  let arrays = List.rev !arrays in
  let functions =
    List.map (fun (f : Typed.fn) -> function_ (start f.span) f) functions
  in
  let imports =
    Symbols.bindings !used
    |> List.filter_map (fun (symbol, value) -> import symbol value)
    |> List.append (List.map import_array arrays)
  in
  let headers =
    Symbols.bindings !used |> List.filter_map (fun (_, value) -> header value)
  in
  { file; adts; imports; headers; variables = arrays @ variables; functions }
