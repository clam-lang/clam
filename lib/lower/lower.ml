module Symbols = Symbol.Map

type values = Interface.value Symbols.t

type state = {
  module_ : Symbol.Module_id.t;
  mutable next_index : int;  (** of a symbol *)
  values : values;
  lines : Source.Lines.t;
  mutable next : int;  (** the next index of a local or a label *)
  mutable locals : Core.local Symbols.t;
  structs : Ty.structs;
  mutable used : values;  (** the top-level names used so far *)
  mutable arrays : Core.variable list;
      (** what the slices in the values of variables point to, the last first *)
}

type lowered = { before : Core.stmt list; value : Core.expr }
(** An expression's effects, then its value. *)

type lowered_place = { setup : Core.stmt list; place : Core.place }
(** The effects of finding a place, then the place. *)

type lowered_sequence = {
  setup : Core.stmt list;
  element : Core.expr -> Core.place;  (** by its index, which is not checked *)
  length : Core.expr option;  (** known of all but a pointer *)
}

let rec ty : Ty.t -> Core.ty = function
  | Integer ty | Enum { underlying = ty; _ } -> Integer ty
  | Floating ty -> Floating ty
  | Bool -> Bool
  | Nullptr -> Pointer Void
  | Pointer { ty = Function called; _ } -> Function_pointer (signature called)
  | Pointer pointee -> Pointer (ty pointee.ty)
  | Optional (Pointer _ as pointer) -> ty pointer
  | Optional _ -> failwith "an optional that is not a pointer"
  | Struct id | Union id | Enum_union id -> Adt id
  | Array { element; length } -> Array { element = ty element; length }
  | Slice element -> Slice (ty element.ty)
  | Function _ -> failwith "a value of a function type"
  | Void -> Void
  | Abstract symbol -> Abstract symbol
  | Error -> failwith "a type that was reported reached Lower"

and signature ({ params; result; is_variadic } : Ty.signature) : Core.signature
    =
  { params = List.map ty params; result = ty result; is_variadic }

let position st (span : Source.Span.t) =
  Source.Lines.position st.lines span.start

let fresh st =
  let index = st.next in
  st.next <- index + 1;
  index

let new_label st = Core.Label (fresh st)
let new_local st name ty : Core.local = { index = fresh st; name; ty }
let temporary st ty = new_local st None ty

let bind st symbol t =
  let local = new_local st (Some (Symbol.name symbol)) (ty t) in
  st.locals <- Symbols.add symbol local st.locals;
  local

let global_of symbol (value : Interface.value) : Core.global =
  match value.linkage with
  | Native -> Native symbol
  | C_symbol -> C_symbol (Symbol.name symbol)
  | C_header { text = name; params; _ } -> (
      match value.kind with
      | Function { params = types; _ } ->
          Header_function
            { name; params = List.combine (List.map ty types) params }
      | Variable slot -> Header_variable { name; ty = ty slot.ty }
      | Constant _ | Expression _ ->
          failwith "what a macro stands for has no symbol")

let use st symbol =
  match Symbols.find_opt symbol st.values with
  | None -> failwith "a symbol with no declaration"
  | Some value ->
      st.used <- Symbols.add symbol value st.used;
      value

let global st symbol = global_of symbol (use st symbol)

let pointer_to_function st symbol : Core.constant =
  let value = use st symbol in
  match value.kind with
  | Function called ->
      Function { global = global_of symbol value; signature = signature called }
  | Variable _ | Constant _ | Expression _ ->
      failwith "a pointer to what is not a function"

let gives : Interface.gives -> Core.gives = function
  | Place -> Pointer_to_place
  | Value -> Value

let direct_callee st symbol : Core.callee =
  match use st symbol with
  | { kind = Expression { gives = given; _ }; linkage = C_header { text; _ } }
    ->
      Header_expression { text; gives = gives given }
  | value -> Direct (global_of symbol value)

let variable_place st symbol : Core.place =
  match Symbols.find_opt symbol st.locals with
  | Some local -> Local local
  | None -> (
      match use st symbol with
      | { kind = Variable slot; _ } as value ->
          Global { global = global_of symbol value; ty = ty slot.ty }
      | { kind = Function _ | Constant _ | Expression _; _ } ->
          failwith "the place of what is not a variable")

let member
    ({ index; name; is_bit_field; range = _; is_unaligned = _ } : Typed.member)
    : Core.member =
  { index; name; is_bit_field }

(* The type of a member, or of the payload of a case. *)
let field_ty st id ({ index; _ } : Typed.member) =
  let field = List.nth (Ty.fields st.structs id) index in
  ty field.slot.ty

(* Of what is in the place. *)
let member_ty st outer m =
  match Core_type.of_place outer with
  | Adt id -> field_ty st id m
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Abstract _ | Array _ | Slice _ ->
      failwith "a member of another type"

let member_place st place m : Core.place =
  Member { place; member = member m; ty = member_ty st place m }

(* The type of the tag of an enum union. *)
let tag_of st (t : Ty.t) =
  match t with
  | Enum_union id -> (
      match Ty.Body_id.Map.find_opt id st.structs with
      | Some (Cases { tag; _ }) -> tag
      | Some (Members _ | Alternatives _) | None ->
          failwith "an enum union with no cases")
  | _ -> failwith "the tag of another type"

let rec laid_out values : Typed.layout -> Core.expr = function
  | Value_at index -> values.(index)
  | Struct_of (id, parts) -> Make_struct (id, List.map (laid_out values) parts)
  | Union_of (id, inside, part) ->
      Make_union { id; member = member inside; value = laid_out values part }

(* Expressions *)

let constant_size length =
  Core.Constant (Integer_value { ty = Integer.size; value = Z.of_int length })

let element_type : Ty.t -> Ty.t = function
  | Array { element; _ } -> element
  | Slice element -> element.ty
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Error
    ->
      failwith "elements of another type"

let array_length : Ty.t -> int = function
  | Array { length; _ } -> length
  | Slice _ | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _
  | Nullptr | Function _ | Enum _ | Struct _ | Union _ | Enum_union _
  | Abstract _ | Error ->
      failwith "the length of another type"

(* Whether reading a place twice costs no more than keeping what is in it. *)
let rec is_cheap_place : Core.place -> bool = function
  | Local _ | Global _ -> true
  | Member { place; _ } | Tag { place; _ } | Payload { place; _ } ->
      is_cheap_place place
  | Deref pointer -> is_cheap pointer
  | Element _ | Pointed_element _ -> false

and is_cheap : Core.expr -> bool = function
  | Load place -> is_cheap_place place
  | _ -> false

let pure value = { before = []; value }
let nothing : Core.expr = Zero Void

(* Hold a value in a temporary, so that later effects do not change it. *)
let hold st { before; value } =
  match value with
  | Core.Constant _ -> { before; value }
  | _ ->
      let local = temporary st (Core_type.of_expr value) in
      {
        before = before @ [ Core.Declare (local, Some value) ];
        value = Load (Local local);
      }

(* Declare a local with what is in a place. *)
let read_into local place : Ty.volatility -> Core.stmt = function
  | Stable -> Declare (local, Some (Load place))
  | Volatile -> Read_volatile (local, place)

(* A `volatile` read is an effect, which happens once and in order. *)
let read st place : Ty.volatility -> lowered = function
  | Stable -> pure (Core.Load place)
  | Volatile ->
      let local = temporary st (Core_type.of_place place) in
      {
        before = [ read_into local place Volatile ];
        value = Load (Local local);
      }

let write place value : Ty.volatility -> Core.stmt = function
  | Stable -> Assign (place, value)
  | Volatile -> Write_volatile (place, value)

(* Expressions evaluated one after another: a value is held when a later one
   has effects. *)
let in_order st operands =
  let step lowered (effects_follow, rest) =
    let lowered = if effects_follow then hold st lowered else lowered in
    let has_effects = not (List.is_empty lowered.before) in
    (effects_follow || has_effects, lowered :: rest)
  in
  let _, operands = List.fold_right step operands (false, []) in
  ( List.concat_map (fun operand -> operand.before) operands,
    List.map (fun operand -> operand.value) operands )

let zero : Core.ty -> Core.constant = function
  | Integer ty -> Integer_value { ty; value = Z.zero }
  | Floating ty -> Floating_value { ty; value = Floating.zero }
  | (Pointer _ | Function_pointer _) as ty -> Null ty
  | Void | Bool | Adt _ | Abstract _ | Array _ | Slice _ ->
      failwith "the zero of another type"

let is_not_zero value : Core.expr =
  Compare (Ne, value, Constant (zero (Core_type.of_expr value)))

let truth value =
  match Core_type.of_expr value with
  | Bool -> value
  | Integer _ | Floating _ | Pointer _ | Void | Function_pointer _ | Adt _
  | Abstract _ | Array _ | Slice _ ->
      is_not_zero value

let integer_type : Ty.t -> Integer.t = function
  | Integer ty | Enum { underlying = ty; _ } -> ty
  | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Function _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ | Error
    ->
      failwith "an integer of another type"

let integer (t : Ty.t) value =
  Core.Constant (Integer_value { ty = integer_type t; value })

let floating_type : Ty.t -> Floating.t = function
  | Floating ty -> ty
  | Integer _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Function _
  | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _
  | Error ->
      failwith "a floating number of another type"

let floating (t : Ty.t) value =
  Core.Constant (Floating_value { ty = floating_type t; value })

let one (t : Ty.t) =
  match t with Floating _ -> floating t Floating.one | _ -> integer t Z.one

(* C's cast from one type to another. *)
let convert st (from : Ty.t) (into : Ty.t) value ~at : Core.expr =
  match (from, into) with
  | _ when ty from = ty into -> value
  | Floating from, (Integer into | Enum { underlying = into; _ }) ->
      Floating_to_integer { from; into; value; at = position st at }
  | _, Bool -> is_not_zero value
  | _ -> Cast (ty into, value)

let in_range st (t : Ty.t) range value ~at =
  Core.In_range { ty = integer_type t; value; range; at = position st at }

(* A result that is stored where it was read, as the type that is there. *)
let stored st (target : Typed.place) t ~computed_in result ~at =
  let value = convert st computed_in t result ~at in
  match target with
  | Member (_, { range = Some range; _ }) -> in_range st t range value ~at
  | Member (_, { range = None; _ }) | Variable _ | Deref _ | Element _ -> value

let floating_operator op =
  match Floating.operator op with
  | Some op -> op
  | None -> failwith "an operator that is only for integers"

let arith st (t : Ty.t) op lhs rhs ~at : Core.expr =
  match t with
  | Floating _ ->
      Floating_arith
        { op = floating_operator op; ty = floating_type t; lhs; rhs }
  | _ -> Arith { op; ty = integer_type t; lhs; rhs; at = position st at }

let negate st (t : Ty.t) value ~at : Core.expr =
  match t with
  | Floating _ -> Floating_negate value
  | _ -> arith st t Sub (integer t Z.zero) value ~at

let text (t : Ty.t) units : Core.expr =
  match t with
  | Pointer { ty = Integer element; _ } -> Constant (Text { element; units })
  | Slice { ty = Integer element; _ } ->
      Make_slice
        {
          element = Integer element;
          pointer = Constant (Text { element; units });
          length = constant_size (List.length units);
        }
  | _ -> failwith "a string literal of another type"

(* The values of variables *)

let new_symbol st name =
  let index = st.next_index in
  st.next_index <- index + 1;
  Symbol.make st.module_ ~index name

(* A variable for an array that the program gives no name. Its own is a number,
   which no name in a program is. *)
let new_array st ty value : Core.place =
  let symbol = new_symbol st (string_of_int (fresh st)) in
  st.arrays <- { symbol; ty; value } :: st.arrays;
  Global { global = Native symbol; ty }

let address st ({ variable; path } : Typed.address) : Core.expr =
  let address_of : Core.place -> Core.expr = function
    | Deref pointer -> pointer
    | place -> Address_of place
  in
  let step place : Typed.step -> Core.place = function
    | To_member m -> member_place st place m
    | To_element index -> Element (place, constant_size index)
    | As t -> Deref (Cast (Pointer (ty t), address_of place))
  in
  List.fold ~init:(variable_place st variable) step path |> address_of

let converted into value : Core.expr =
  if Core_type.of_expr value = into then value else Cast (into, value)

let adt_id : Core.ty -> Symbol.Body_id.t = function
  | Adt id -> id
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Abstract _ | Array _ | Slice _ ->
      failwith "the members of another type"

let rec constant st (into : Core.ty) : Typed.constant -> Core.expr = function
  | Int_value { ty; value } -> Constant (Integer_value { ty; value })
  | Floating_value { ty; value } -> Constant (Floating_value { ty; value })
  | Bool_value b -> Constant (Bool_value b)
  | Null_value t -> Constant (Null (ty t))
  | Function_address { symbol; ty = t } ->
      Constant (pointer_to_function st symbol) |> converted (ty t)
  | Address a -> address st a
  | Text_value { element; units; ty = t } ->
      Constant (Text { element; units }) |> converted (ty t)
  | Array_value values -> constant_array st (Core_type.element into) values
  | Zero_value -> Zero into
  | Slice_value { element; elements; length } ->
      let element = ty element in
      let pointer = first_of st element elements in
      Make_slice { element; pointer; length = constant_size length }
  | Struct_value values ->
      let id = adt_id into in
      let value_of (_, (field : Ty.field)) = constant st (ty field.slot.ty) in
      Make_struct (id, List.map2 value_of (Ty.members st.structs id) values)
  | Union_value { member = m; value } ->
      let id = adt_id into in
      let value = constant st (field_ty st id m) value in
      Make_union { id; member = member m; value }
  | Case_value { union = id; case; payload } ->
      let tag = tag_of st (Enum_union id) in
      let value_of = constant st (field_ty st id case) in
      let payload = Option.fold ~none:nothing ~some:value_of payload in
      Make_case { id; case = member case; tag; payload }

and constant_array st element values : Core.expr =
  Make_array { element; values = List.map (constant st element) values }

(* What a slice points to. *)
and first_of st element : Typed.elements -> Core.expr = function
  | Unnamed [] -> Pointer_to_nothing element
  | Unnamed values ->
      let value = constant_array st element values in
      let array = new_array st (Core_type.of_expr value) value in
      Address_of (Element (array, constant_size 0))
  | Starting_at first -> address st first
  | Text_units units -> (
      match element with
      | Integer element -> Constant (Text { element; units })
      | _ -> failwith "text of what is not a character")

let case_value : Typed.constant -> Core.constant = function
  | Int_value { ty; value } -> Integer_value { ty; value }
  | Bool_value b -> Bool_value b
  | Floating_value _ | Null_value _ | Function_address _ | Address _
  | Text_value _ | Array_value _ | Zero_value | Slice_value _ | Struct_value _
  | Union_value _ | Case_value _ ->
      failwith "a case that is not a number or a `bool`"

let check st kind (t : Ty.t) value ~limit ~at : Core.expr =
  Check_position
    { kind; ty = integer_type t; value; limit; at = position st at }

(* What a branch declares without a value is declared before the branch instead,
   so that an unnamed array lasts as long as the block it is written in. *)
let hoisted stmts =
  stmts
  |> List.partition (function Core.Declare (_, None) -> true | _ -> false)

let branch condition then_ else_ =
  let then_declared, then_ = hoisted then_ in
  let else_declared, else_ = hoisted else_ in
  then_declared @ else_declared @ [ Core.If { condition; then_; else_ } ]

let rec expr st (e : Typed.expr) =
  match (e.ty, e.desc) with
  | Void, (Call _ | Convert _ | Conditional _) ->
      { before = effects st e; value = nothing }
  | _ -> used st e

and used st (e : Typed.expr) =
  match e.desc with
  | Int value -> pure (integer e.ty value)
  | Floating value -> pure (floating e.ty value)
  | Bool b -> pure (Constant (Bool_value b))
  | Null -> pure (Constant (Null (ty e.ty)))
  | Function symbol -> pure (Constant (pointer_to_function st symbol))
  | Text units -> pure (text e.ty units)
  | Load { place = p; qualifiers = { volatility; _ } } ->
      let { setup; place } = place st p in
      let { before; value } = read st place volatility in
      { before = setup @ before; value }
  | Address_of p ->
      let { setup; place } = place st p in
      { before = setup; value = Address_of place }
  | Member_of { value; member = m } ->
      map (expr st value) (fun value ->
          Core.Member_of { value; member = member m; ty = ty e.ty })
  | Members { values; layout } -> make_members st values layout
  | Case_of { case; payload } -> make_case st e.ty case payload
  | Elements elements -> make_array st e.ty elements
  | Zeroes -> pure (Core.Zero (ty e.ty))
  | Slice_literal elements -> slice_literal st e.ty elements
  | Element_of { array; index; at } -> element_of st array index ~at
  | Part { base; low; high; at } -> part st e.ty base low high ~at
  | Length_of slice ->
      map (expr st slice) (fun slice -> Core.Slice_length slice)
  | Pointer_of slice ->
      map (expr st slice) (fun slice -> Core.Slice_pointer slice)
  | Coerce operand -> map (expr st operand) (coerce operand.ty e.ty)
  | Negate { operand; at } -> map (expr st operand) (negate st e.ty ~at)
  | Bit_not operand ->
      map (expr st operand) (fun value ->
          Core.Bit_not (integer_type e.ty, value))
  | Convert { value; at } -> map (expr st value) (convert st value.ty e.ty ~at)
  | In_range { value; range; at } ->
      map (expr st value) (in_range st e.ty range ~at)
  | To_enum { value; enumerators; at } -> to_enum st e.ty value enumerators ~at
  | Not operand -> map (condition st operand) (fun value -> Core.Not value)
  | Arith { op; lhs; rhs; at } -> binary st lhs rhs (arith st e.ty op ~at)
  | Compare (op, a, b) -> binary st a b (fun a b -> Core.Compare (op, a, b))
  | And (a, b) ->
      select st (condition st a) ~then_:(condition st b)
        ~else_:(pure (Constant (Bool_value false)))
  | Or (a, b) ->
      select st (condition st a)
        ~then_:(pure (Constant (Bool_value true)))
        ~else_:(condition st b)
  | Conditional { condition = c; then_; else_ } ->
      select st (condition st c) ~then_:(expr st then_) ~else_:(expr st else_)
  | Assert_present { pointer; at } ->
      map (expr st pointer) (fun value ->
          Core.Assert_present
            { ty = ty pointer.ty; pointer = value; at = position st at })
  | Default { value; default } ->
      let value = expr st value |> hold st in
      select st (map value is_not_zero) ~then_:(pure value.value)
        ~else_:(expr st default)
  | Step { target; direction; value; at } ->
      step st e.ty target direction value ~at
  | Call { callee; args } ->
      let result = temporary st (ty e.ty) in
      {
        before = call st ~result:(Some result) callee args;
        value = Load (Local result);
      }
  | Invalid -> failwith "an expression that was reported reached Lower"

and place st : Typed.place -> lowered_place = function
  | Variable symbol -> { setup = []; place = variable_place st symbol }
  | Deref pointer ->
      let { before; value } = expr st pointer in
      { setup = before; place = Deref value }
  | Member (outer, m) ->
      let { setup; place } = place st outer in
      { setup; place = member_place st place m }
  | Element { base; index; at } -> element st base index ~at ~held:false

(* A place that later effects do not move: the pointer that leads to it, if
   there is one, is held. *)
and held_place st : Typed.place -> lowered_place = function
  | Variable symbol -> { setup = []; place = variable_place st symbol }
  | Deref pointer ->
      let { before; value } = expr st pointer |> hold st in
      { setup = before; place = Deref value }
  | Member (outer, m) ->
      let { setup; place } = held_place st outer in
      { setup; place = member_place st place m }
  | Element { base; index; at } -> element st base index ~at ~held:true

(* [held] is whether later effects must not move the place. *)
and element st base (index : Typed.expr) ~at ~held =
  let lowered = expr st index in
  let effects_follow = held || not (List.is_empty lowered.before) in
  let { setup; element; length } = sequence st base ~held:effects_follow in
  let lowered =
    match length with
    | None -> lowered
    | Some limit -> map lowered (check st Index index.ty ~limit ~at)
  in
  let { before; value } = if held then hold st lowered else lowered in
  { setup = setup @ before; place = element value }

and sequence st (base : Typed.sequence) ~held =
  match base with
  | In_array { place = p; length } ->
      let { setup; place } = if held then held_place st p else place st p in
      {
        setup;
        element = (fun index -> Element (place, index));
        length = Some (constant_size length);
      }
  | In_slice slice ->
      let lowered = expr st slice in
      let { before; value } =
        if held || not (is_cheap lowered.value) then hold st lowered
        else lowered
      in
      {
        setup = before;
        element = (fun index -> Pointed_element (Slice_pointer value, index));
        length = Some (Slice_length value);
      }
  | At_pointer pointer ->
      let lowered = expr st pointer in
      let { before; value } = if held then hold st lowered else lowered in
      {
        setup = before;
        element = (fun index -> Pointed_element (value, index));
        length = None;
      }

(* An element of an array that is not in a place, which is put in one. *)
and element_of st (array : Typed.expr) index ~at =
  let { before; value } = expr st array in
  let local = temporary st (Core_type.of_expr value) in
  let limit = constant_size (array_length array.ty) in
  let index = map (expr st index) (check st Index index.ty ~limit ~at) in
  {
    before = before @ (Core.Declare (local, Some value) :: index.before);
    value = Load (Element (Local local, index.value));
  }

(* The end is checked against the length, then the start against the end. *)
and part st t base low high ~at =
  let bound = Option.map (fun e -> (e, expr st e)) in
  let low = bound low and high = bound high in
  let has_effects = function
    | Some (_, { before; _ }) -> not (List.is_empty before)
    | None -> false
  in
  let low =
    if has_effects high then
      Option.map (fun (e, lowered) -> (e, hold st lowered)) low
    else low
  in
  let { setup; element; length } =
    sequence st base ~held:(has_effects low || has_effects high)
  in
  let length =
    match length with
    | Some length -> length
    | None -> failwith "a slice of what has no length"
  in
  let checked kind bound ~limit ~default =
    match bound with
    | None -> pure default
    | Some ((e : Typed.expr), { value; _ }) ->
        pure (check st kind e.ty value ~limit ~at) |> hold st
  in
  let effects = function Some (_, { before; _ }) -> before | None -> [] in
  let high_end = checked Slice_end high ~limit:length ~default:length in
  let start =
    checked Slice_start low ~limit:high_end.value ~default:(constant_size 0)
  in
  let part_length : Core.expr =
    match low with
    | None -> high_end.value
    | Some _ ->
        Arith
          {
            op = Sub;
            ty = Integer.size;
            lhs = high_end.value;
            rhs = start.value;
            at = position st at;
          }
  in
  {
    before = setup @ effects low @ effects high @ high_end.before @ start.before;
    value =
      Make_slice
        {
          element = ty (element_type t);
          pointer = Address_of (element start.value);
          length = part_length;
        };
  }

and make_array st t elements =
  let before, values = elements |> List.map (expr st) |> in_order st in
  { before; value = Make_array { element = ty (element_type t); values } }

(* A statement that goes to [failed] where the check fails, and what does it. *)
and or_fail st failed stmt failure ~at : Core.stmt list =
  [ Labeled (failed, [ stmt ]); Fail { failure; at = position st at } ]

and to_enum st into (operand : Typed.expr) enumerators ~at =
  let from = integer_type operand.ty in
  let { before; value } = expr st operand |> hold st in
  let found = new_label st in
  let failed = new_label st in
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
  {
    before =
      before
      @ [ Core.Labeled (found, or_fail st failed search No_enumerator ~at) ];
    value = Cast (ty into, value);
  }

(* The array is declared apart from its value, so that [hoisted] finds it. *)
and slice_literal st t elements =
  let element = ty (element_type t) in
  let length = List.length elements in
  match elements with
  | [] ->
      let pointer = Core.Pointer_to_nothing element in
      pure (Core.Make_slice { element; pointer; length = constant_size 0 })
  | _ :: _ ->
      let { before; value } = make_array st t elements in
      let local = temporary st (Array { element; length }) in
      let pointer = Core.Address_of (Element (Local local, constant_size 0)) in
      {
        before =
          before @ [ Core.Declare (local, None); Assign (Local local, value) ];
        value = Make_slice { element; pointer; length = constant_size length };
      }

(* Optional pointers are pointers here, and a null is of every type. *)
and coerce from into (value : Core.expr) : Core.expr =
  match value with
  | Constant (Null _) -> Constant (Null (ty into))
  | _ when ty from = ty into -> value
  | _ -> Cast (ty into, value)

and make_members st values layout =
  let before, values = values |> List.map (expr st) |> in_order st in
  { before; value = laid_out (Array.of_list values) layout }

and make_case st t case payload =
  let make payload : Core.expr =
    match t with
    | Enum_union id ->
        Make_case { id; case = member case; tag = tag_of st t; payload }
    | _ -> failwith "a case of what is not an enum union"
  in
  match payload with
  | None -> pure (make nothing)
  | Some payload -> map (expr st payload) make

and map { before; value } (f : Core.expr -> Core.expr) =
  { before; value = f value }

and binary st a b (f : Core.expr -> Core.expr -> Core.expr) =
  match in_order st [ expr st a; expr st b ] with
  | before, [ a; b ] -> { before; value = f a b }
  | _ -> failwith "two operands became another number"

and condition st e = map (expr st e) truth

(* Only the selected side is evaluated, so its effects go in a branch. *)
and select st condition ~then_ ~else_ =
  match (then_.before, else_.before) with
  | [], [] ->
      map condition (fun condition ->
          Core.Select { condition; then_ = then_.value; else_ = else_.value })
  | _ ->
      let result = temporary st (Core_type.of_expr then_.value) in
      let side { before; value } =
        before @ [ Core.Assign (Local result, value) ]
      in
      let choose = branch condition.value (side then_) (side else_) in
      {
        before = condition.before @ (Core.Declare (result, None) :: choose);
        value = Load (Local result);
      }

and step st t
    ({ place = target; qualifiers = { volatility; _ } } : Typed.access)
    direction value ~at =
  let { setup; place } = held_place st target in
  let op : Operator.arith = match direction with Up -> Add | Down -> Sub in
  let computed_in = Ty.promoted t in
  let changed old =
    let old = convert st t computed_in old ~at in
    let result = arith st computed_in op old (one computed_in) ~at in
    stored st target t ~computed_in result ~at
  in
  match (value, volatility) with
  | Before, _ ->
      let kept = temporary st (ty t) in
      {
        before =
          setup
          @ [
              read_into kept place volatility;
              write place (changed (Load (Local kept))) volatility;
            ];
        value = Load (Local kept);
      }
  (* It is not read again. *)
  | After, Volatile ->
      let kept = temporary st (ty t) in
      let { before; value = old } = read st place volatility in
      {
        before =
          setup @ before
          @ [
              Declare (kept, Some (changed old));
              write place (Load (Local kept)) volatility;
            ];
        value = Load (Local kept);
      }
  | After, Stable ->
      {
        before = setup @ [ Assign (place, changed (Load place)) ];
        value = Load place;
      }

(* The function is found before the arguments, and called after them. *)
and call st ~result (callee : Typed.expr) args : Core.stmt list =
  match callee.desc with
  | Function symbol ->
      let before, args = List.map (expr st) args |> in_order st in
      before @ [ Call { result; callee = direct_callee st symbol; args } ]
  | _ -> (
      match List.map (expr st) (callee :: args) |> in_order st with
      | before, pointer :: args ->
          before @ [ Call { result; callee = Through pointer; args } ]
      | _, [] -> failwith "a call of nothing")

(* An expression whose value is not used, which may have none. *)
and effects st (e : Typed.expr) : Core.stmt list =
  match (e.ty, e.desc) with
  | Void, Call { callee; args } -> call st ~result:None callee args
  | Void, Convert { value; _ } -> effects st value
  | Void, Conditional { condition = c; then_; else_ } ->
      let { before; value } = condition st c in
      before @ branch value (effects st then_) (effects st else_)
  | _ -> (
      let { before; value } = expr st e in
      match value with
      | Constant _ | Load (Local _ | Global _) -> before
      | _ -> before @ [ Discard value ])

(* Statements *)

(* A variable is in scope in its own initializer, so it is declared before an
   initializer that has it. *)
let local st
    ({ symbol; ty; qualifiers = { volatility; _ }; initializer_ } : Typed.local)
    : Core.stmt list =
  let local = bind st symbol ty in
  match initializer_ with
  | None -> [ Declare (local, None) ]
  | Some e ->
      let { before; value } = expr st e in
      (Core.Declare (local, None) :: before)
      @ [ write (Local local) value volatility ]

let header_with value_of st ({ declared; condition } : Typed.header) =
  let declared = List.concat_map (local st) declared in
  let { before; value } = value_of st condition in
  { before = declared @ before; value }

let header = header_with condition

type union = {
  at : Core.place;  (** where it is, which a case can have a pointer into *)
  read_from : Core.place;
      (** what has its tag and payload: the same, or a copy if it is `volatile`,
          so that it is read once *)
}

(* A `switch` is on the value itself. *)
type switched_on = {
  first : Core.stmt list;
  selector : Core.expr;
  union : union option;  (** what it is on, if that is an enum union *)
}

(* An enum union that is in no place is put in one. *)
let locate_union st (e : Typed.expr) =
  match e.desc with
  | Load { place; qualifiers = { volatility; _ } } -> (
      let { setup; place } = held_place st place in
      match volatility with
      | Stable -> (setup, { at = place; read_from = place })
      | Volatile ->
          let copy = temporary st (Core_type.of_place place) in
          ( setup @ [ Core.Read_volatile (copy, place) ],
            { at = place; read_from = Local copy } ))
  | _ ->
      let ({ before; value } : lowered) = expr st e in
      let local = temporary st (Core_type.of_expr value) in
      ( before @ [ Core.Declare (local, Some value) ],
        { at = Local local; read_from = Local local } )

(* An enum union is switched on by its tag. *)
let switched st (h : Typed.header) : switched_on =
  match h.condition.ty with
  | Enum_union _ ->
      let declared = List.concat_map (local st) h.declared in
      let setup, union = locate_union st h.condition in
      let ty = tag_of st h.condition.ty in
      {
        first = declared @ setup;
        selector = Load (Tag { place = union.read_from; ty });
        union = Some union;
      }
  | _ ->
      let { before; value } = header_with expr st h in
      { first = before; selector = value; union = None }

(* The place is found before the right side is evaluated. *)
let assign st
    ({ place = target; qualifiers = { volatility; _ } } : Typed.access) compound
    (value : Typed.expr) : Core.stmt list =
  match (compound : Typed.compound option) with
  | None ->
      let right = expr st value in
      let { setup; place } =
        if List.is_empty right.before then place st target
        else held_place st target
      in
      setup @ right.before @ [ write place right.value volatility ]
  | Some { op; at; target_ty; computed_in } -> (
      let { setup; place } = held_place st target in
      let old =
        map (read st place volatility) (convert st target_ty computed_in ~at)
      in
      match in_order st [ old; expr st value ] with
      | before, [ old; value ] ->
          let result = arith st computed_in op old value ~at in
          let changed = stored st target target_ty ~computed_in result ~at in
          setup @ before @ [ write place changed volatility ]
      | _ -> failwith "two operands became another number")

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

and stmt_breaks label : Core.stmt -> bool = function
  | Break target -> target = label
  | Switch { cases; default; _ } ->
      default = label || List.exists (fun (_, target) -> target = label) cases
  | If { then_; else_; _ } -> breaks label then_ || breaks label else_
  | Loop { body; _ } | Labeled (_, body) | Block body -> breaks label body
  | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Call _
  | Discard _ | Fail _ | Return _ ->
      false

(* A block that can be left early, if anything in it does so. *)
let labeled label body : Core.stmt list =
  if breaks label body then [ Labeled (label, body) ] else body

let rec declares body = List.exists stmt_declares body

and stmt_declares : Core.stmt -> bool = function
  | Declare _ | Read_volatile _ | Call { result = Some _; _ } -> true
  | Labeled (_, body) -> declares body
  | Call { result = None; _ }
  | Assign _ | Write_volatile _ | Discard _ | If _ | Loop _ | Break _ | Switch _
  | Fail _ | Block _ | Return _ ->
      false

(* The statements of a function, a loop, an arm of an `if` or a block. A block at
   the end of them ends where they do, so it is not needed. *)
let scope body : Core.stmt list =
  match List.rev body with
  | Core.Block last :: before -> List.rev_append before last
  | _ -> body

(* A block, if anything is declared in it. Its only use is to say how long that
   lasts. *)
let block body : Core.stmt list =
  let body = scope body in
  if declares body then [ Block body ] else body

let leave_unless label { before; value = condition } : Core.stmt list =
  before @ [ If { condition; then_ = []; else_ = [ Break label ] } ]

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

let rec stmt st exits : Typed.stmt -> Core.stmt list = function
  | Local l -> local st l
  | Assign { target; compound; value } -> assign st target compound value
  | Expr e -> effects st e
  | Return { value = None; deferred } ->
      stmts st exits deferred @ [ Core.Return nothing ]
  | Return { value = Some e; deferred } -> return_value st exits e deferred
  | Block body -> block (stmts st exits body)
  | If { header = h; then_; else_ } ->
      let { before; value = condition } = header st h in
      let then_ = scope (stmts st exits then_) in
      let else_ = scope (stmts st exits else_) in
      let choose = Core.If { condition; then_; else_ } in
      block (before @ [ choose ])
  | While { label; header = h; body } ->
      let before leave = leave_unless leave (header st h) in
      loop st exits label ~before ~body ~after:(fun _ -> [])
  | Do { label; body; condition = c } ->
      let after leave = leave_unless leave (condition st c) in
      loop st exits label ~before:(fun _ -> []) ~body ~after
  | For { label; init; condition = c; step; body } ->
      let init = stmts st exits init in
      let before leave =
        match c with
        | None -> []
        | Some c -> leave_unless leave (condition st c)
      in
      let after _ = stmts st exits step in
      block (init @ loop st exits label ~before ~body ~after)
  | Loop { label; body } ->
      let nothing _ = [] in
      loop st exits label ~before:nothing ~body ~after:nothing
  | Switch { label; header = h; clauses; otherwise } ->
      [ switch st exits label h clauses otherwise ]
  | Break label -> [ Break (find label exits).leave ]
  | Continue label -> [ Break (continue label exits) ]
  | Invalid_stmt -> failwith "a statement that was reported reached Lower"

and stmts st exits list = List.concat_map (stmt st exits) list

(* What is deferred can change what the value was computed from. *)
and return_value st exits e deferred =
  let lowered = expr st e in
  let deferred = stmts st exits deferred in
  let { before; value } =
    if List.is_empty deferred then lowered else hold st lowered
  in
  before @ deferred @ [ Return value ]

(* [before] and [after] are what each iteration does around the body, given the
   label that leaves the loop. A `continue` leaves the body alone. What they
   declare without a value is declared before the loop, so that an unnamed array
   lasts into the next iteration, as in C. *)
and loop st exits label ~before ~body ~after : Core.stmt list =
  let leave = new_label st in
  let continue = new_label st in
  let before_declared, before = hoisted (before leave) in
  let exits = add label { leave; continue = Some continue } exits in
  let body = labeled continue (stmts st exits body) in
  let after_declared, after = hoisted (after leave) in
  before_declared @ after_declared
  @ [ Core.Loop { label = leave; body = scope (before @ body @ after) } ]

(* Each clause has a block around the ones before it and the [Switch], and its
   body comes after that block:
   {v
     leave: { second: { first: { switch ... } body of first } body of second }
   v}
   What a body declares without a value is declared before them all, as it lasts
   until the end of the `switch` in C. *)
and switch st exits label h clauses otherwise : Core.stmt =
  let leave = new_label st in
  let exits = add label { leave; continue = None } exits in
  let { first; selector; union } = switched st h in
  let clauses =
    List.map
      (fun ({ cases; bound; body } : Typed.clause) ->
        let entry = new_label st in
        let bound = Option.map (bind_payload st union) bound in
        let declared, body = hoisted (stmts st exits body) in
        { entry; cases; declared; body = block (Option.to_list bound @ body) })
      clauses
  in
  let default, unmatched =
    match (List.find_opt has_default clauses, otherwise) with
    | Some { entry; _ }, _ -> (entry, None)
    | None, Nothing -> (leave, None)
    | None, Impossible at ->
        let unmatched = new_label st in
        (unmatched, Some at)
  in
  let dispatch : Core.stmt =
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
    | None -> [ dispatch ]
    | Some at -> or_fail st default dispatch No_case ~at
  in
  let enter inner { entry; body; _ } = Core.Labeled (entry, inner) :: body in
  let declared = List.concat_map (fun { declared; _ } -> declared) clauses in
  Labeled (leave, first @ declared @ List.fold ~init:dispatched enter clauses)

(* The variable for what the case holds, which its body starts with. *)
and bind_payload st union ({ symbol; case; ty = t; by } : Typed.bound) :
    Core.stmt =
  let payload_of place : Core.place =
    Payload { place; member = member case; ty = member_ty st place case }
  in
  let value : Core.expr =
    match (union, by) with
    | Some { read_from; _ }, Copy -> Load (payload_of read_from)
    | Some { at; _ }, Pointer_to -> Address_of (payload_of at)
    | None, _ -> failwith "a payload of what is not an enum union"
  in
  Declare (bind st symbol t, Some value)

and constants st t cases =
  cases
  |> List.filter_map (function
    | Typed.Value value -> Some (case_value value)
    | Case { index; _ } ->
        Some (Integer_value { ty = tag_of st t; value = Z.of_int index })
    | Default -> None)

(* Declarations *)

let param st ({ symbol; ty = t } : Typed.param) =
  match symbol with
  | Some symbol -> bind st symbol t
  | None -> temporary st (ty t)

let function_ st ({ symbol; params; result; body } : Typed.fn) : Core.fn =
  ignore (global st symbol);
  let params = List.map (param st) params in
  let body = scope (stmts st Labels.empty body) in
  { symbol; params; result = ty result; body }

let variable st ({ symbol; ty = t; value } : Typed.variable) : Core.variable =
  let ty = ty t in
  ignore (global st symbol);
  { symbol; ty; value = constant st ty value }

module Body_id = Symbol.Body_id

let adt id (body : Ty.body) : Core.adt =
  let ty_of (field : Ty.field) = field.slot.ty in
  let field ({ name; slot; bits; is_unaligned = _ } : Ty.field) : Core.field =
    match (bits, name) with
    | None, _ -> Whole (ty slot.ty)
    | Some { width; laid_out_as }, Some _ -> Bits { ty = ty laid_out_as; width }
    | Some { width; laid_out_as }, None ->
        Padding { ty = ty laid_out_as; width }
  in
  let (body, packing) : Core.body * int option =
    match body with
    | Members { fields; packing } -> (Struct (List.map field fields), packing)
    | Alternatives { fields; packing } ->
        (Union (List.map field fields), packing)
    | Cases { tag; cases } ->
        let payloads = List.map (fun case -> ty (ty_of case)) cases in
        (Enum_union { tag; payloads }, None)
  in
  { id; body; packing }

let types_of ({ params; result; is_variadic = _ } : Core.signature) =
  result :: params

let types_from_header : Interface.kind -> Core.ty list = function
  | Variable slot -> [ ty slot.ty ]
  | Function called -> types_of (signature called)
  | Expression { slot; gives } ->
      types_of (signature (Interface.evaluating slot gives))
  | Constant _ -> failwith "a constant that is linked against"

let declaration symbol (value : Interface.value) : Core.import =
  let global = global_of symbol value in
  match value.kind with
  | Variable slot -> Import_variable (global, ty slot.ty)
  | Function called -> Import_function (global, signature called)
  | Constant _ | Expression _ -> failwith "a value that is linked against"

let import symbol (value : Interface.value) : Core.import =
  match value.linkage with
  | C_header _ -> Import_header (types_from_header value.kind)
  | Native | C_symbol -> declaration symbol value

let import_array ({ symbol; ty; _ } : Core.variable) : Core.import =
  Import_variable (Native symbol, ty)

let header (value : Interface.value) =
  match value.linkage with
  | C_header entity -> Some entity
  | Native | C_symbol -> None

let run ~(interface : Interface.t) ~file ~text
    ({ module_; next_index; functions; variables; structs } : Typed.t) : Core.t
    =
  let st =
    {
      module_;
      next_index;
      values = interface.values;
      lines = Source.Lines.of_text text;
      next = 0;
      locals = Symbols.empty;
      structs;
      used = Symbols.empty;
      arrays = [];
    }
  in
  let adts = Body_id.Map.mapi adt structs in
  let variables = List.map (variable st) variables in
  let arrays = List.rev st.arrays in
  let functions = List.map (function_ st) functions in
  let imports =
    Symbols.bindings st.used
    |> List.map (fun (symbol, value) -> import symbol value)
    |> List.append (List.map import_array arrays)
  in
  let headers =
    Symbols.bindings st.used |> List.filter_map (fun (_, value) -> header value)
  in
  { file; adts; imports; headers; variables = arrays @ variables; functions }
