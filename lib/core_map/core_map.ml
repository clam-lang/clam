open Core

type mapper = {
  abstract : Symbol.t -> slot;
  body : Symbol.Body_id.t -> Symbol.Body_id.t;
  global : global -> global;
  constant : constant -> constant;
}

(* Types *)

(* What [abstract] gives for a type can say something about each place that holds
   one, as `virtio::desc_t` does for a `Key`:

     Key* at    ->    alignas(16) struct desc* at

   It is the same for an array of a `Key`. So this goes through a type only once,
   with the place that holds it: to ask [abstract] two times for one type would
   double the work at each functor in another. *)
let rec slot mapper ({ ty = held; access; alignment } as place : slot) : slot =
  let holding ty : slot = { place with ty } in
  match held with
  | Abstract symbol ->
      let said = mapper.abstract symbol in
      {
        said with
        access = Qualifier.both_access access said.access;
        alignment =
          (match alignment with
          | Own -> said.alignment
          | Less _ | More _ -> alignment);
      }
  | Array { element; length } ->
      let element = slot mapper (holding element) in
      { element with ty = Array { element = element.ty; length } }
  | Adt id -> holding (Adt (mapper.body id))
  | Pointer { pointee; access; alignment; aliasing } ->
      let { ty; access; alignment } : slot =
        slot mapper { ty = pointee; access; alignment }
      in
      holding (Pointer { pointee = ty; access; alignment; aliasing })
  | Function_pointer called ->
      holding (Function_pointer (signature mapper called))
  | Slice { element; access; alignment } ->
      let { ty; access; alignment } : slot =
        slot mapper { ty = element; access; alignment }
      in
      holding (Slice { element = ty; access; alignment })
  | Integer _ | Floating _ | Bool | Void -> place

and ty mapper held = (slot mapper (Core_type.unqualified held)).ty

and signature mapper { params; result; is_variadic } =
  {
    params = Iarray.map (ty mapper) params;
    result = ty mapper result;
    is_variadic;
  }

let local mapper (local : local) = { local with slot = slot mapper local.slot }

(* Values *)

let constant mapper (value : constant) =
  mapper.constant
  @@
  match value with
  | Null held -> Null (ty mapper held)
  | Function { global = called; signature = its } ->
      Function
        { global = mapper.global called; signature = signature mapper its }
  | Zero held -> Zero (ty mapper held)
  | Align_of held -> Align_of (slot mapper held)
  | Integer_value _ | Floating_value _ | Bool_value _ | Text _ -> value

let index mapper = function
  | Index_local l -> Index_local (local mapper l)
  | Index_constant _ as index -> index

let projection mapper = function
  | Member { member; slot = held } -> Member { member; slot = slot mapper held }
  | Element at -> Element (index mapper at)
  | Deref_element at -> Deref_element (index mapper at)
  | (Deref | Tag _) as projection -> projection

let projections mapper = List.map (projection mapper)

let place mapper { root; projections = steps } =
  let root =
    match root with
    | Local l -> Local (local mapper l)
    | Global { global = g; slot = held } ->
        Global { global = mapper.global g; slot = slot mapper held }
  in
  { root; projections = projections mapper steps }

let aggregate mapper part = function
  | Make_struct (made, parts) ->
      Make_struct (ty mapper made, List.map part parts)
  | Make_union { id; member; value } ->
      Make_union { id = mapper.body id; member; value = part value }
  | Make_case { id; case; tag; payload } ->
      Make_case { id = mapper.body id; case; tag; payload = part payload }
  | Make_array { element; values } ->
      Make_array
        { element = ty mapper element; values = Iarray.map part values }

let rec static mapper : static -> static = function
  | Constant c -> Constant (constant mapper c)
  | Address_of { root; projections = steps; slot = at } ->
      let root =
        match root with
        | Variable { global = g; slot = held } ->
            Variable { global = mapper.global g; slot = slot mapper held }
        | Variable_at at -> Variable_at (static mapper at)
      in
      Address_of
        { root; projections = projections mapper steps; slot = slot mapper at }
  | Cast (into, value) -> Cast (ty mapper into, static mapper value)
  | Aggregate made -> Aggregate (aggregate mapper (static mapper) made)

let operand mapper : operand -> operand = function
  | Constant c -> Constant (constant mapper c)
  | Load from -> Load (place mapper from)

let rvalue mapper : rvalue -> rvalue =
  let operand = operand mapper in
  function
  | Use value -> Use (operand value)
  | Address_of { place = of_; slot = at } ->
      Address_of { place = place mapper of_; slot = slot mapper at }
  | Aggregate made -> Aggregate (aggregate mapper operand made)
  | Check_bound check ->
      Check_bound
        { check with value = operand check.value; limit = operand check.limit }
  | Cast (into, value) -> Cast (ty mapper into, operand value)
  | In_range check -> In_range { check with value = operand check.value }
  | Floating_to_integer from ->
      Floating_to_integer { from with value = operand from.value }
  | Assert_present { ty = held; pointer; at } ->
      Assert_present { ty = ty mapper held; pointer = operand pointer; at }
  | Arith arith ->
      Arith { arith with lhs = operand arith.lhs; rhs = operand arith.rhs }
  | Bit_not (integer, value) -> Bit_not (integer, operand value)
  | Floating_arith arith ->
      Floating_arith
        { arith with lhs = operand arith.lhs; rhs = operand arith.rhs }
  | Floating_negate (floating, value) ->
      Floating_negate (floating, operand value)
  | Compare (op, lhs, rhs) -> Compare (op, operand lhs, operand rhs)
  | Not value -> Not (operand value)

(* Statements *)

let rec stmt mapper { kind; span } = { kind = stmt_kind mapper kind; span }
and stmts mapper = List.map (stmt mapper)

and stmt_kind mapper = function
  | Declare (l, value) ->
      Declare (local mapper l, Option.map (rvalue mapper) value)
  | Assign (into, value) -> Assign (place mapper into, rvalue mapper value)
  | Read_volatile (l, from) -> Read_volatile (local mapper l, place mapper from)
  | Write_volatile (into, value) ->
      Write_volatile (place mapper into, operand mapper value)
  | Call { result; callee; args } ->
      Call
        {
          result = Option.map (local mapper) result;
          callee = operand mapper callee;
          args = List.map (operand mapper) args;
        }
  | If { condition; then_; else_ } ->
      If
        {
          condition = operand mapper condition;
          then_ = stmts mapper then_;
          else_ = stmts mapper else_;
        }
  | Loop { label; body } -> Loop { label; body = stmts mapper body }
  | Labeled (label, body) -> Labeled (label, stmts mapper body)
  | Switch { value; cases; default } ->
      Switch { value = operand mapper value; cases; default }
  | Block body -> Block (stmts mapper body)
  | Return value -> Return (operand mapper value)
  | (Break _ | Fail _) as kind -> kind

(* A module *)

let fn mapper (f : fn) =
  {
    f with
    params = List.map (local mapper) f.params;
    result = ty mapper f.result;
    body = stmts mapper f.body;
  }

let variable mapper (v : variable) =
  { v with slot = slot mapper v.slot; value = static mapper v.value }

let member_decl mapper = function
  | Whole held -> Whole (slot mapper held)
  | Bits { slot = held; width } -> Bits { slot = slot mapper held; width }
  | Padding { ty = held; width } -> Padding { ty = ty mapper held; width }

let body mapper = function
  | Struct members -> Struct (Iarray.map (member_decl mapper) members)
  | Union members -> Union (Iarray.map (member_decl mapper) members)
  | Enum_union { tag; payloads } ->
      Enum_union { tag; payloads = Iarray.map (slot mapper) payloads }

let adt mapper { id; number; body = held; layout } =
  { id; number; body = body mapper held; layout }

let import mapper = function
  | Import_function (g, its) ->
      Import_function (mapper.global g, signature mapper its)
  | Import_variable (g, held) ->
      Import_variable (mapper.global g, slot mapper held)
