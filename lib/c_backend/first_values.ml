open Core
module Indexes = Set.Make (Int)
module Locals = Map.Make (Int)

(* A variable that C can't assign, by the number of its first values. *)
type held =
  | Declared_with_value
  | Behind of local  (** the pointer to the one that has the value *)

type t = {
  held : held Locals.t;  (** by the index of the variable *)
  mutable next_local : int;
  mutable next_label : int;
}

(* Everything in a statement, with those inside of it. *)
let rec all_stmts stmts =
  List.concat_map
    (fun ({ kind; _ } as stmt : stmt) ->
      stmt
      ::
      (match kind with
      | If { then_; else_; _ } -> all_stmts then_ @ all_stmts else_
      | Loop { body; _ } | Labeled (_, body) | Block body -> all_stmts body
      | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Call _
      | Break _ | Switch _ | Fail _ | Return _ ->
          []))
    stmts

let declared_by ({ kind; _ } : stmt) =
  match kind with
  | Declare (local, _)
  | Read_volatile (local, _)
  | Call { result = Some local; _ } ->
      Some local
  | Call { result = None; _ }
  | Assign _ | Write_volatile _ | If _ | Loop _ | Labeled _ | Break _ | Switch _
  | Fail _ | Block _ | Return _ ->
      None

(* The variable that an assignment is to, as a whole. *)
let assigned_by ({ kind; _ } : stmt) =
  match kind with
  | Assign ({ root = Local local; projections = [] }, _)
  | Write_volatile ({ root = Local local; projections = [] }, _) ->
      Some local
  | Assign _ | Write_volatile _ | Declare _ | Read_volatile _ | Call _ | If _
  | Loop _ | Labeled _ | Break _ | Switch _ | Fail _ | Block _ | Return _ ->
      None

let indexes_of found stmts =
  List.filter_map found stmts
  |> List.map (fun ({ index; _ } : local) -> index)
  |> Indexes.of_list

let labels_of ({ kind; _ } : stmt) =
  match kind with
  | Loop { label = Label index; _ } | Labeled (Label index, _) -> Some index
  | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Call _ | If _
  | Break _ | Switch _ | Fail _ | Block _ | Return _ ->
      None

let new_local t ty =
  let index = t.next_local in
  t.next_local <- index + 1;
  { index; kind = Variable None; slot = Core_type.unqualified ty }

let new_label t =
  let index = t.next_label in
  t.next_label <- index + 1;
  Label index

let place_of local = { root = Local local; projections = [] }

let place t ({ root; projections } as at) =
  match root with
  | Global _ -> at
  | Local { index; _ } -> (
      match Locals.find_opt index t.held with
      | Some (Behind pointer) ->
          { root = Local pointer; projections = Deref :: projections }
      | Some Declared_with_value | None -> at)

let operand t = function
  | Constant _ as constant -> constant
  | Load from -> Load (place t from)

let aggregate t = function
  | Make_struct (ty, values) -> Make_struct (ty, List.map (operand t) values)
  | Make_union union -> Make_union { union with value = operand t union.value }
  | Make_case case -> Make_case { case with payload = operand t case.payload }
  | Make_array array ->
      Make_array { array with values = Iarray.map (operand t) array.values }

let rvalue t = function
  | Use e -> Use (operand t e)
  | Address_of { place = at; slot } -> Address_of { place = place t at; slot }
  | Aggregate parts -> Aggregate (aggregate t parts)
  | Check_bound check ->
      Check_bound
        {
          check with
          value = operand t check.value;
          limit = operand t check.limit;
        }
  | Cast (ty, e) -> Cast (ty, operand t e)
  | Assert_present present ->
      Assert_present { present with pointer = operand t present.pointer }
  | Arith arith ->
      Arith { arith with lhs = operand t arith.lhs; rhs = operand t arith.rhs }
  | In_range range -> In_range { range with value = operand t range.value }
  | Floating_to_integer convert ->
      Floating_to_integer { convert with value = operand t convert.value }
  | Bit_not (ty, e) -> Bit_not (ty, operand t e)
  | Floating_arith arith ->
      Floating_arith
        { arith with lhs = operand t arith.lhs; rhs = operand t arith.rhs }
  | Floating_negate (ty, e) -> Floating_negate (ty, operand t e)
  | Compare (op, a, b) -> Compare (op, operand t a, operand t b)
  | Not e -> Not (operand t e)

(* Whether something in [stmts] gives a variable from outside of them its first
   value. *)
let gives_value_outside t stmts =
  let all = all_stmts stmts in
  let given =
    indexes_of assigned_by all
    |> Indexes.filter (fun index -> Locals.mem index t.held)
  in
  not (Indexes.subset given (indexes_of declared_by all))

let first_value t ({ index; slot; _ } as local : local) value =
  match Locals.find_opt index t.held with
  | None -> None
  | Some Declared_with_value -> Some [ Declare (local, Some value) ]
  | Some (Behind pointer) ->
      let own = { (new_local t slot.ty) with slot } in
      Some
        [
          Declare (own, Some value);
          Assign (place_of pointer, Address_of { place = place_of own; slot });
        ]

let rec stmt t ({ kind; span } as whole : stmt) : stmt list =
  let made kind = { kind; span } in
  match kind with
  | Declare (local, None) -> (
      match Locals.find_opt local.index t.held with
      | None -> [ whole ]
      | Some Declared_with_value -> []
      | Some (Behind pointer) -> [ made (Declare (pointer, None)) ])
  | Declare (local, Some e) -> [ made (Declare (local, Some (rvalue t e))) ]
  | Assign (at, e) ->
      let e = rvalue t e in
      let given =
        Option.bind (assigned_by whole) (fun local -> first_value t local e)
      in
      Option.value given ~default:[ Assign (place t at, e) ] |> List.map made
  | Write_volatile (at, e) ->
      let e = operand t e in
      let given =
        Option.bind (assigned_by whole) (fun local ->
            first_value t local (Use e))
      in
      Option.value given ~default:[ Write_volatile (place t at, e) ]
      |> List.map made
  | Read_volatile (local, from) ->
      [ made (Read_volatile (local, place t from)) ]
  | Call { result; callee; args } ->
      let args = List.map (operand t) args in
      [ made (Call { result; callee = operand t callee; args }) ]
  | If { condition; then_; else_ }
    when gives_value_outside t then_ || gives_value_outside t else_ ->
      without_braces t ~made (operand t condition) then_ else_
  | If { condition; then_; else_ } ->
      let condition = operand t condition in
      [ made (If { condition; then_ = stmts t then_; else_ = stmts t else_ }) ]
  | Loop { body; _ } when gives_value_outside t body ->
      failwith "a loop that gives a variable outside of it its first value"
  | Loop { label; body } -> [ made (Loop { label; body = stmts t body }) ]
  | Labeled (label, body) -> [ made (Labeled (label, stmts t body)) ]
  | Block body when gives_value_outside t body -> stmts t body
  | Block body -> [ made (Block (stmts t body)) ]
  | Switch switch ->
      [ made (Switch { switch with value = operand t switch.value }) ]
  | Return e -> [ made (Return (operand t e)) ]
  | Break _ | Fail _ -> [ whole ]

(* The `if` only jumps. *)
and without_braces t ~made condition then_ else_ =
  let after = new_label t and otherwise = new_label t in
  let jump = If { condition; then_ = []; else_ = [ made (Break otherwise) ] } in
  let first =
    Labeled (otherwise, (made jump :: stmts t then_) @ [ made (Break after) ])
  in
  [ made (Labeled (after, made first :: stmts t else_)) ]

and stmts t body = List.concat_map (stmt t) body

(* 1 more than the largest. *)
let next indexes = Indexes.max_elt_opt indexes |> Option.fold ~none:0 ~some:succ

let declare_with_value ~is_assignable body =
  let all = all_stmts body in
  let count counts (local : local) =
    let count = function
      | None -> Some (local, 1)
      | Some (_, count) -> Some (local, count + 1)
    in
    if is_assignable local.slot.ty then counts
    else Locals.update local.index count counts
  in
  let counts =
    List.filter_map assigned_by all |> List.fold ~init:Locals.empty count
  in
  if Locals.is_empty counts then body
  else
    let t =
      {
        held = Locals.empty;
        next_local = next (indexes_of declared_by all);
        next_label = next (List.filter_map labels_of all |> Indexes.of_list);
      }
    in
    let held (({ slot; _ } : local), count) =
      if count = 1 then Declared_with_value
      else Behind (new_local t (Core_type.pointer_to slot))
    in
    let held = Locals.map held counts in
    stmts { t with held } body
