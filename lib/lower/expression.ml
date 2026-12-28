module Build = Core_build
open Build
open Lower_type
open State
open Operation

type sequence =
  | In_array of { array : Core.place; length : int }
  | In_slice of Core.place
  | At_pointer of Core.place  (** which has no length *)

(* A macro that stands for an expression is a function to [Check], which gives
   its value, or a pointer to its place. *)
let call_by_name st symbol args result : Core.stmt_kind =
  let value = use_global st symbol in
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

let sequence_length : sequence -> Core.operand option = function
  | In_array { length; _ } -> Some (Constant (Constant.size length))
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
      constant_value Constant.nothing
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
  | Int value -> pure (constant_value (Constant.integer e.ty value))
  | Floating value -> pure (constant_value (Constant.floating e.ty value))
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
      coerce st ~from:inner.ty ~into:e.ty value
  | Negate { operand = inner; at } ->
      let+ value = operand st inner in
      negate st e.ty value ~at
  | Bit_not inner ->
      let+ value = operand st inner in
      Core.Bit_not (integer_type e.ty, value)
  | Convert { value; at } ->
      let* converted = rvalue st value in
      convert st ~from:value.ty ~into:e.ty converted ~at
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
  | Logical_and (a, b) ->
      let a = truth_of st a in
      let b = truth_of st b in
      select st a ~then_:b ~else_:(pure (constant_value (Bool_value false)))
  | Logical_or (a, b) ->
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
  | Null_coalesce { value; default } ->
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
  let* sequence, i = both ~hold:(hold_sequence st) sequence i in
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
  let limit : Core.operand = Constant (Constant.size (array_length array.ty)) in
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
  let bounds = both ~hold:hold_bound low high in
  let* sequence, (low, high) = both ~hold:(hold_sequence st) sequence bounds in
  let length =
    match sequence_length sequence with
    | Some length -> length
    | None -> failwith "a slice of what has no length"
  in
  let* high_end = checked Slice_end high ~limit:length ~default:length in
  let* start =
    let default : Core.operand = Constant (Constant.size 0) in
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
    emit st.supply
      (Labeled (found, Block.or_fail st failed search No_enumerator ~at))
  in
  Core.Cast (ty into, value)

(* The array is declared apart from its value, so that [hoisted] finds it. *)
and slice_literal st values elements ~element:held =
  let element = slot held in
  let length : Core.operand = Constant (Constant.size (List.length elements)) in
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
      let slot = Core_type.unqualified (Core_type.of_rvalue array) in
      let local = Build.variable st.supply None slot in
      let place = place_of_local local in
      let* () = emit st.supply (Declare (local, None)) in
      let* () = emit st.supply (Assign (place, array)) in
      let first = project place [ Element (Constant.index 0) ] in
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
    | None -> pure (Core.Constant Constant.nothing)
    | Some payload -> operand st payload
  in
  Core.Aggregate
    (Make_case { id; case = member case; tag = tag_of st t; payload })

and binary st a b f =
  let a = operand st a in
  let b = operand st b in
  let+ a, b = both ~hold:(hold st.supply) a b in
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
  let* old = convert st ~from:t ~into:computed_in (use old) ~at in
  let* old = Build.operand st.supply old in
  let result =
    arith st computed_in op old (Constant (Constant.one computed_in)) ~at
  in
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
  | _ ->
      let callee = operand st callee in
      let args = operands st args in
      let+ callee, args = both ~hold:(hold st.supply) callee args in
      fun result -> Core.Call { result; callee; args }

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
