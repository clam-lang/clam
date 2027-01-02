module Build = Core_build
open Build
open Lower_type
open State
open Operation

(* What is indexed, once it has been found. How its length is known and how an
   element is reached depend on which it is:

   {v
                               length        element
     int[4] a      a[i]        4, fixed      a[%1]
     int[] xs      xs[i]       xs.len        xs.ptr[%1]
     int* p        p[i]        not known     p[i], not checked
   v} *)
type sequence =
  | In_array of { array : Core.place; length : int }
  | In_slice of Core.place
  | At_pointer of Core.place  (** which has no length *)

(* The statement that calls the function [symbol].

   A macro that stands for an expression is a function to [Check], which gives
   its value, or a pointer to its place. The second is no call in Core. It is
   the address of the place, as in `return c::errno;`:

   {v
     int* %0 = &header::errno;
     return *%0;
   v} *)
let call_by_name st symbol args result : Core.stmt_kind =
  let value = use_global st symbol in
  match (value.kind, args) with
  | Expression { slot = held; gives = Place }, [] ->
      let slot = slot held in
      let root : Core.root = Global { global = global_of symbol value; slot } in
      let address : Core.rvalue =
        Address_of { place = { root; projections = [] }; slot }
      in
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

(* The same elements, whatever is written later. In `xs[next(&xs)]` the slice is
   copied first, as the index can change it:

   {v
     int[] %12 = xs;
     int[]* %10 = &xs;
     int %11 = next(%10);
     unsigned long %13 = #check_index(%11, %12.len);
     return %12.ptr[%13];
   v} *)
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

(* A value that comes from one of two sides, of which only one is evaluated.
   This is `?:`, `&&`, `||` and `??`. Each side assigns to one temporary:

   {v
     bool in(int[] xs, size_t i) {
         return i < xs.len && xs[i] > 0;
     }

                     bool %3 = i < xs.len;
                     bool %4;
                          |
                       if (%3)
                      /       \
     unsigned long %2 =        %4 = false;
       #check_index(i, xs.len);     |
     %4 = xs.ptr[%2] > 0;           |
                      \       /
                     return %4;
   v}

   The index is checked only where the first operand holds, which is what the
   program relies on.

   The other three only differ in the sides. In `a || b` the first one is
   `true`, and `p ?? q` tests whether `p` is null. *)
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

(* [layout] with [put i] for each [Value_at i] in it. *)
let rec with_values put : Typed.layout -> Typed.layout = function
  | Value_at index -> put index
  | Struct_of (id, parts) -> Struct_of (id, List.map (with_values put) parts)
  | Union_of (id, member, part) -> Union_of (id, member, with_values put part)
  | Array_of (element, parts) ->
      Array_of (element, List.map (with_values put) parts)

(* The braces in other braces as a part of those. In [{ 1, { a, 2 } }] the second
   value is a list of its own, which can be for an anonymous member:

   {v
     values    0: 1    1: { a, 2 }        0: 1    1: a    2: 2
     layout    Struct_of S                Struct_of S
                 |-- Value_at 0             |-- Value_at 0
                 +-- Value_at 1             +-- Struct_of (the member)
                                                  |-- Value_at 1
                                                  +-- Value_at 2
   v} *)
let rec without_inner_braces values layout =
  let add (first, values, layouts) (value : Typed.expr) =
    let inner, layout =
      match value.kind with
      | Members { values; layout } -> without_inner_braces values layout
      | _ -> (Iarray.of_list [ value ], Typed.Value_at 0)
    in
    let layout = with_values (fun i -> Typed.Value_at (first + i)) layout in
    (first + Iarray.length inner, inner :: values, layout :: layouts)
  in
  let _, inner, layouts = List.fold ~init:(0, [], []) add values in
  let layouts = List.rev layouts |> Array.of_list in
  (Iarray.concat (List.rev inner), with_values (Array.get layouts) layout)

(* What has the type `void` has no value to compute, but something can still ask
   for it. It is lowered to what it does, and the value is the only one that
   `void` has. *)
let rec rvalue st (e : Typed.expr) : Core.rvalue Build.t =
  let st = within st e.span in
  match (e.ty, e.kind) with
  | Void, (Call _ | Convert _ | Conditional _) ->
      let+ () = effects st e in
      constant_value Constant.nothing
  | _ -> non_void_rvalue st e

and operand st (e : Typed.expr) =
  let st = within st e.span in
  let* value = rvalue st e in
  Build.operand st.supply value

and place_of_value st e =
  let* value = operand st e in
  Build.place st.supply value

(* An expression whose type is not `void`. There is an arm for each kind, and
   what takes more than a line or two has a function of its own below. *)
and non_void_rvalue st (e : Typed.expr) =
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
      let+ outer = place_of_value st value in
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
      let* () = emit st.supply (call (Some result)) in
      let+ () = fail_if_returned st callee ~at:e.span in
      use (Load (place_of_local result))
  | Invalid -> failwith "an expression that was reported reached Lower"

and place st : Typed.place -> Core.place Build.t = function
  | Variable symbol -> pure (variable_place st symbol)
  | Deref pointer ->
      let+ pointer = place_of_value st pointer in
      project pointer [ Deref ]
  | Member (outer, m) ->
      let+ outer = place st outer in
      member_place st outer m
  | Element { base; index; at } -> element st base index ~at

(* `xs[i]` as a place. The sequence is found, then the index is evaluated, and
   only then is it checked, against the length that the sequence had at
   first. *)
and element st base (index : Typed.expr) ~at =
  let sequence = sequence st base in
  let i = operand st index in
  let* sequence, i = both ~hold:(hold_sequence st) sequence i in
  let* i =
    match sequence_length sequence with
    | None -> pure i
    | Some limit ->
        Build.operand st.supply (check_bound st Index index.ty i ~limit ~at)
  in
  let+ i = Build.index st.supply i in
  element_place sequence i

and sequence st : Typed.sequence -> sequence Build.t = function
  | In_array { place = p; length } ->
      let+ array = place st p in
      In_array { array; length }
  | In_slice slice ->
      let+ slice = place_of_value st slice in
      In_slice slice
  | At_pointer pointer ->
      let+ pointer = place_of_value st pointer in
      At_pointer pointer

(* An element of an array that is not in a place, as in `three()[i]`. The array
   is put in a temporary, whose element is then read. *)
and element_of st (array : Typed.expr) index ~at =
  let* value = rvalue st array in
  let* local = declare st.supply value in
  let* i = operand st index in
  let limit : Core.operand = Constant (Constant.size (array_length array.ty)) in
  let* i =
    Build.operand st.supply (check_bound st Index index.ty i ~limit ~at)
  in
  let+ i = Build.index st.supply i in
  use (Load (project (place_of_local local) [ Element i ]))

and part_of_slice st slice part =
  let+ slice = place_of_value st slice in
  use (Load (part slice))

(* A slice of a part of an array or a slice, `xs[a..b]`. Both bounds are
   evaluated first. Then the end is checked against the length, and the start
   against the end, which it can be equal to:

   {v
     0            a                 b            xs.len
     |------------|=================|------------|
                  |                 |
                  %25 <= %24        %24 <= xs.len

     unsigned long %24 = #check_slice_end(b, xs.len);
     unsigned long %25 = #check_slice_start(a, %24);
     unsigned long %26 = %24 - %25;
     int* %27 = &xs.ptr[%25];
     int[] %28 = (int[]){.ptr = %27, .len = %26};
   v}

   A bound that is left out is the start or the length, which need no check, and
   without a first bound there is nothing to subtract. *)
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
        Build.operand supply (check_bound st kind ty value ~limit ~at)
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

(* `#to_enum(Color, n)` is a search for `n` among the values of the enumerators.
   {!Block.or_fail} shows what comes out. A value that the type of `n` does not
   have cannot be found, so it is left out, and so is one that two enumerators
   share. *)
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

(* A slice literal is an unnamed array, and a slice of all of it:

   {v
     int[] ys = { xs[0], 2 };

     unsigned long %2 = #check_index(0, xs.len);      the values
     int[2] %3;                                       the array
     %3 = (int[2]){xs.ptr[%2], 2};
     int* %4 = &%3[0];                                the slice
     ys = (int[]){.ptr = %4, .len = 2};
   v}

   The array is a [Variable] and not a [Temporary], as the slice points to it.
   It is declared apart from its value, so that {!Core_build.hoisted} finds the
   declaration and a branch or a loop can move it in front of itself.

   An empty literal has no array. Its pointer is an aligned address that is
   not null ({!Constant.aligned_address}). *)
and slice_literal st values elements ~element:held =
  let element = slot held in
  let length : Core.operand =
    Constant (Constant.size (Iarray.length elements))
  in
  match Iarray.to_list elements with
  | [] ->
      let+ pointer =
        Build.operand st.supply
          (Cast
             ( Core_type.pointer_to element,
               Constant (Constant.aligned_address element) ))
      in
      Core.Aggregate (Build.slice ~element ~pointer ~length)
  | _ :: _ as elements ->
      let* array =
        make_members st values
          (Array_of (Ty.drop_outer_restrict held.ty, elements))
      in
      let slot =
        {
          (Core_type.unqualified (Core_type.of_rvalue array)) with
          alignment = element.alignment;
        }
      in
      let local = Build.variable st.supply None slot in
      let place = place_of_local local in
      let* () = emit st.supply (Declare (local, None)) in
      let* () = emit st.supply (Assign (place, array)) in
      let first = project place [ Element (Constant.index 0) ] in
      let+ pointer = pointer_to st first ~element in
      Core.Aggregate (Build.slice ~element ~pointer ~length)

(* `{ .y = a, .x = b }`. The values are evaluated in the order written, and
   [laid_out] then puts each where it belongs. *)
and make_members st values layout =
  let values, layout = without_inner_braces values layout in
  let* values = operands st (Iarray.to_list values) in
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

(* [f] of two operands, of which the first is held if the second writes. *)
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

(* What `++` or `--` stores, given what was there. It is computed as C does, in
   a type that is no narrower than `int`, and converted back. For a `short x`:

   {v
     int %20 = (int)%19;                  %19 is what was there
     int %21 = %20 + 1;
     (short)%21
   v} *)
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

(* The value of a `++` or `--` that is used. It is what was there or what is
   stored, and the place is not read again for either:

   {v
     int y = x++;                 int y = ++x;

     int %2 = x;                  int %5 = x + 1;
     x = %2 + 1;                  x = %5;
     y = %2;                      y = %5;
   v} *)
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

(* The function is found before the arguments, and called after them. A pointer
   to a function is held if an argument writes.

   What comes back still has to be given the local for its result. That is
   [None] if the value is not used, or if there is none. *)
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

(* After a call of a function that is `noreturn`, so that Core does not go on from
   there either:

     int pick(int n) {            int pick(int n) {
         if (n > 0) return n;         if (%1) { return n; }
         c::exit(1);                  header::exit(1);
     }                                #fail "returned";
                                  } *)
and fail_if_returned st (callee : Typed.expr) ~at =
  match callee.kind with
  | Function symbol when never_returns (use_global st symbol) ->
      emit st.supply (Fail { failure = Returned; at = position st at })
  | _ -> pure ()

(* An expression whose value is not used. Only the kinds that have something
   else to do than to compute it have an arm. A `x++;` needs no copy of the old
   value, so it is `x = x + 1;`. *)
and effects st (e : Typed.expr) : unit Build.t =
  let st = within st e.span in
  match (e.ty, e.kind) with
  | _, Call { callee; args } ->
      let* call = call st callee args in
      let* () = emit st.supply (call None) in
      fail_if_returned st callee ~at:e.span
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
