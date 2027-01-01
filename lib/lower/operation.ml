module Build = Core_build
open Build
open Lower_type
open State

let use operand : Core.rvalue = Use operand
let constant_value value : Core.rvalue = Use (Constant value)

let is_anonymous (member : Core.member) =
  Option.is_none member.name && not member.is_bit_field

(* The parts of a struct with their members. *)
let parts_of_struct st id parts =
  List.map2
    (fun (index, ({ name; bits; slot; _ } : Ty.member)) part ->
      let member : Core.member =
        { index; name; is_bit_field = Option.is_some bits }
      in
      (member, Lower_type.slot slot, part))
    (State.members st id) parts

(* Whether what is in the anonymous members that get a value is assigned. What is
   `const` can't be. A struct of a header has no body then, so this one is of
   Clam, and the C has a name for the type of the member. *)
let is_made_in_steps st id (layout : Typed.layout) =
  let has_value index =
    match layout with
    | Struct_of _ -> true
    | Union_of (_, inside, _) -> Int.equal inside.index index
    | Value_at _ | Array_of _ -> false
  in
  let anonymous =
    State.members st id
    |> List.filter_map (fun (index, (member : Ty.member)) ->
        if Option.is_none member.name && has_value index then Some member
        else None)
  in
  (not (List.is_empty anonymous))
  && List.for_all
       (fun ({ slot; _ } : Ty.member) -> State.is_assignable st slot)
       anonymous

(* From the outside in. For a struct with an array in it, as in
   `{ .side = a, .at = { b, 0 }, .kind = 1 }`, the parts become temporaries:

   {v
     int[2] %2 = (int[2]){b, 0};
     struct@40 %3 = (struct@40){.side = a};     an anonymous union
     Shape %4 = (Shape){1, %3, %2};
   v} *)
let rec laid_out st values : Typed.layout -> Core.rvalue Build.t = function
  | Value_at index -> pure (use values.(index))
  | (Struct_of (id, _) | Union_of (id, _, _)) as layout
    when is_made_in_steps st id layout ->
      in_steps st values id layout
  | Struct_of (id, parts) ->
      let+ parts = all (List.map (laid_out_part st values) parts) in
      Core.Aggregate (Make_struct (Adt id, parts))
  | Union_of (id, inside, part) ->
      let+ value = laid_out_part st values part in
      Core.Aggregate (Make_union { id; member = member inside; value })
  | Array_of (element, parts) ->
      let+ values = all (List.map (laid_out_part st values) parts) in
      Core.Aggregate
        (Make_array { element = ty element; values = Iarray.of_list values })

and laid_out_part st values part =
  let* value = laid_out st values part in
  Build.operand st.supply value

(* C has no name for the type of an anonymous member of a struct of a header, so no
   variable can have such a value. What is in the member is assigned. A struct of
   Clam is made in the same way, as in the body of a functor it can stand for one
   of a header. With

     struct shape { int kind; union { int side; float radius; }; };

   the value `{ .side = a, .kind = 1 }` is

   {v
     struct shape shape;
     shape = (struct shape){1, (union@20){}};
     shape.<1>.side = a;
   v} *)
and in_steps st values id layout =
  let local = Build.variable st.supply None (Core_type.unqualified (Adt id)) in
  let place = Build.place_of_local local in
  let zero_if_anonymous (member, ({ ty; _ } : Core.slot), part) =
    if is_anonymous member then pure (Core.Constant (Zero ty))
    else laid_out_part st values part
  in
  let* start =
    match layout with
    | Struct_of (_, parts) ->
        let+ parts =
          parts_of_struct st id parts |> List.map zero_if_anonymous |> all
        in
        Core.Aggregate (Make_struct (Adt id, parts))
    | Union_of _ | Value_at _ | Array_of _ ->
        pure (constant_value (Zero (Adt id)))
  in
  let* () = emit st.supply (Declare (local, None)) in
  let* () = emit st.supply (Assign (place, start)) in
  let+ () = assign_inside_anonymous st values place layout in
  use (Load place)

(* What is in the anonymous members of what is at [place]. One that has no value
   in the source is a [Value_at], the zero that is there already. *)
and assign_inside_anonymous st values place layout =
  let assign (member, slot, part) =
    if not (is_anonymous member) then pure ()
    else
      let place = Build.project place [ Member { member; slot } ] in
      let* () = assign_parts st values place part in
      assign_inside_anonymous st values place part
  in
  let+ _ = parts_at st layout |> List.map assign |> all in
  ()

and assign_parts st values place layout =
  let assign (member, slot, part) =
    if is_anonymous member then pure ()
    else
      let* value = laid_out st values part in
      emit st.supply
        (Assign (Build.project place [ Member { member; slot } ], value))
  in
  let+ _ = parts_at st layout |> List.map assign |> all in
  ()

and parts_at st : Typed.layout -> _ = function
  | Struct_of (id, parts) -> parts_of_struct st id parts
  | Union_of (id, inside, part) ->
      [ (member inside, State.adt_member_slot st id inside, part) ]
  | Value_at _ -> []
  | Array_of _ -> failwith "an anonymous member that is an array"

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

let is_not_zero value : Core.rvalue =
  Compare (Ne, value, Constant (Constant.zero (Core_type.of_operand value)))

let truth st value =
  match Core_type.of_rvalue value with
  | Bool -> pure value
  | Integer _ | Floating _ | Pointer _ | Void | Function_pointer _ | Adt _
  | Abstract _ | Array _ | Slice _ ->
      let+ value = Build.operand st.supply value in
      is_not_zero value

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

(* The type can have a `const` that is on a local, which Core leaves out:

   {v
     const int y = x;            int* %3 = &y;
     auto p = &y;                p = (const int* )%3;
   v} *)
let address_of st place ~as_ =
  let { alignment; _ } : Core.slot = Core_type.pointee as_ in
  let slot = { (Core_type.of_place place) with alignment } in
  let address : Core.rvalue = Address_of { place; slot } in
  if Core_type.equal (Core_type.of_rvalue address) as_ then pure address
  else retyped st as_ address

let pointer_to st place ~element =
  let* address = address_of st place ~as_:(Core_type.pointer_to element) in
  Build.operand st.supply address

let convert st ~(from : Ty.t) ~(into : Ty.t) value ~at =
  if Core_type.equal (ty from) (ty into) then pure value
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

let stored st (target : Typed.place) t ~computed_in result ~at =
  let checked t range value =
    let+ value = Build.operand st.supply value in
    in_range st t range value ~at
  in
  let converted = convert st ~from:computed_in ~into:t ~at in
  match (target, computed_in) with
  | Member (_, { range = Some range; _ }), Integer _ ->
      let* value = checked computed_in range result in
      converted value
  | Member (_, { range = Some range; _ }), _ ->
      let* value = converted result in
      checked t range value
  | (Member (_, { range = None; _ }) | Variable _ | Deref _ | Element _), _ ->
      converted result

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

(* A floating number is not subtracted from zero, as that loses the sign of a
   zero: `0.0 - 0.0` is `0.0` and not `-0.0`. *)
let negate st (t : Ty.t) value ~at : Core.rvalue =
  match t with
  | Floating ty -> Floating_negate (ty, value)
  | _ -> arith st t Sub (Constant (Constant.integer t Z.zero)) value ~at

let text (t : Ty.t) units : Core.rvalue =
  match t with
  | Pointer { pointee = Integer element; _ } ->
      constant_value (Text { element; units })
  | Slice ({ element = Integer element; _ } as slice) ->
      Aggregate
        (Build.slice
           ~element:(slot (Ty.element slice))
           ~pointer:(Core.Constant (Text { element; units }))
           ~length:(Core.Constant (Constant.size (Iarray.length units))))
  | _ -> failwith "a string literal of another type"

let check_bound st kind (t : Ty.t) value ~limit ~at : Core.rvalue =
  Check_bound { kind; ty = integer_type t; value; limit; at = position st at }

(* Optional pointers are pointers here, so `T*` to `T*?` changes nothing. A null
   is of every pointer type, so it is made again with the new one. *)
let coerce st ~from ~into (value : Core.rvalue) =
  match value with
  | Use (Constant (Null _)) -> pure (constant_value (Null (ty into)))
  | _ when Core_type.equal (ty from) (ty into) -> pure value
  | _ -> retyped st (ty into) value
