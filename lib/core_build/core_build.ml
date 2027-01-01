open Core

(* The statements, in order, as a tree. Joining two makes one node, so it takes
   the same time however many there are, and [stmts] makes the list once, at the
   end. *)
type code = Nothing | One of stmt | Both of code * code

type 'a t = {
  code : code;
  writes : bool;  (** whether it can change what an earlier [Load] reads *)
  value : 'a;
}

let pure value = { code = Nothing; writes = false; value }

let append a b =
  match (a, b) with
  | Nothing, code | code, Nothing -> code
  | (One _ | Both _), (One _ | Both _) -> Both (a, b)

let ( let* ) { code; writes; value } f =
  let next = f value in
  {
    code = append code next.code;
    writes = writes || next.writes;
    value = next.value;
  }

let ( let+ ) built f = { built with value = f built.value }
let value { value; _ } = value

let all list =
  let add item rest =
    let* item = item in
    let+ rest = rest in
    item :: rest
  in
  List.fold_right add list (pure [])

let stmts { code; _ } =
  let rec add code rest =
    match code with
    | Nothing -> rest
    | One stmt -> stmt :: rest
    | Both (a, b) -> add a (add b rest)
  in
  add code []

(* Names *)

(* The one thing here that changes: each index is given once. *)
type counter = { mutable next : int }
type supply = { counter : counter; span : Source.Span.t }

let counter () = { next = 0 }
let supply counter span = { counter; span }
let within supply span = { supply with span }
let span { span; _ } = span

let fresh { counter; _ } =
  let index = counter.next in
  counter.next <- index + 1;
  index

let local supply kind slot : local = { index = fresh supply; kind; slot }
let variable supply name slot = local supply (Variable name) slot
let temporary supply ty = local supply Temporary (Core_type.unqualified ty)
let label supply = Label (fresh supply)

(* Places *)

let place_of_local local = { root = Local local; projections = [] }

let project place projections =
  { place with projections = place.projections @ projections }

(* Slices *)

let slice_member index name ty =
  let slot = Core_type.unqualified ty in
  Member { member = { index; name = Some name; is_bit_field = false }; slot }

let slice_pointer slice =
  let { ty; _ } = Core_type.of_place slice in
  let element = Core_type.slice_element ty in
  project slice [ slice_member 0 "ptr" (Core_type.pointer_to element) ]

let slice_length slice =
  project slice [ slice_member 1 "len" (Integer Integer.size) ]

let slice ~element ~pointer ~length =
  Make_struct (Core_type.slice_of element, [ pointer; length ])

(* What a later statement cannot change.

   A place is fixed if it is in a temporary and gets there without following a
   pointer or using an index that is a variable. Reading it later gives the same
   value, so it is never held:

   {v
     %4            fixed
     %4.x          fixed: a member of a temporary
     %4[%5]        fixed: both are temporaries
     %4[i]         not: i can change
     %4->x         not: what a pointer points to can change
     a             not: a is a variable
   v} *)

let is_fixed_index = function
  | Index_constant _ | Index_local { kind = Temporary; _ } -> true
  | Index_local { kind = Variable _; _ } -> false

let is_fixed_projection = function
  | Deref | Deref_element _ -> false
  | Element index -> is_fixed_index index
  | Member _ | Tag _ -> true

let is_fixed { root; projections } =
  match root with
  | Local { kind = Temporary; _ } ->
      List.for_all is_fixed_projection projections
  | Local { kind = Variable _; _ } | Global _ -> false

(* Statements *)

(* Whether an earlier [Load] could give another value after the statement.

   This errs on the side of yes: a loop or a block counts without a look inside,
   and so does an [If], for which [if_] knows better. An unneeded copy is
   harmless. A variable of a C header can be a macro, such as `errno`, which can
   call a function to find its place, so taking its address counts too. *)
let can_write ({ kind; _ } : stmt) =
  match kind with
  | Assign (place, _) -> not (is_fixed place)
  | Write_volatile _ | Call _ | If _ | Loop _ | Labeled _ | Switch _ | Block _
  | Declare
      ( _,
        Some
          (Address_of
             {
               place = { root = Global { global = Header_variable _; _ }; _ };
               _;
             }) ) ->
      true
  | Declare _ | Read_volatile _ | Break _ | Fail _ | Return _ -> false

let stmt { span; _ } kind : stmt = { kind; span }
let made stmt = { code = One stmt; writes = can_write stmt; value = () }
let emit supply kind = made (stmt supply kind)

let of_stmts stmts =
  let+ _ = all (List.map made stmts) in
  ()

let hoisted stmts =
  List.partition
    (fun ({ kind; _ } : stmt) ->
      match kind with
      | Declare ({ kind = Variable _; _ }, None) -> true
      | _ -> false)
    stmts

let if_ supply condition ~then_ ~else_ =
  let then_declared, then_stmts = hoisted (stmts then_) in
  let else_declared, else_stmts = hoisted (stmts else_) in
  let* () = of_stmts (then_declared @ else_declared) in
  let kind = If { condition; then_ = then_stmts; else_ = else_stmts } in
  (* Not [emit], which would say that every [If] writes. *)
  {
    code = One (stmt supply kind);
    writes = then_.writes || else_.writes;
    value = ();
  }

(* Values *)

let declare supply rvalue =
  let local = temporary supply (Core_type.of_rvalue rvalue) in
  let+ () = emit supply (Declare (local, Some rvalue)) in
  local

let operand supply = function
  | Use operand -> pure operand
  | rvalue ->
      let+ local = declare supply rvalue in
      Load (place_of_local local)

let place supply = function
  | Load place -> pure place
  | Constant _ as operand ->
      let+ local = declare supply (Use operand) in
      place_of_local local

let index supply = function
  | Constant (Integer_value { ty; value }) ->
      pure (Index_constant { ty; value })
  | Load { root = Local local; projections = [] } -> pure (Index_local local)
  | operand ->
      let+ local = declare supply (Use operand) in
      Index_local local

(* Order *)

let hold supply = function
  | Constant _ as operand -> pure operand
  | Load place as operand when is_fixed place -> pure operand
  | Load _ as operand ->
      let+ local = declare supply (Use operand) in
      Load (place_of_local local)

let hold_index supply = function
  | index when is_fixed_index index -> pure index
  | Index_constant _ as index -> pure index
  | Index_local local ->
      let+ held = declare supply (Use (Load (place_of_local local))) in
      Index_local held

let hold_projection supply = function
  | Element index ->
      let+ index = hold_index supply index in
      Element index
  | Deref_element index ->
      let+ index = hold_index supply index in
      Deref_element index
  | (Deref | Member _ | Tag _) as projection -> pure projection

(* The steps that lead to the last pointer that is followed, and those from
   there on. It is [None] if no pointer is followed.

   {v
     p.next.counts[%4]

     Deref   Member next   |   Deref   Member counts   Element %4
     to the pointer p->next    from it
   v} *)
let split_at_pointer projections =
  let rec split before = function
    | [] -> None
    | next :: rest as from_here -> (
        match split (next :: before) rest with
        | Some _ as later -> later
        | None when Core_type.is_through_pointer next ->
            Some (List.rev before, from_here)
        | None -> None)
  in
  split [] projections

(* Only the last pointer has to be held: once it is copied, it does not matter
   what happens to those that led to it. In the example above that gives
   `%8->counts[%4]`, with `Node* %8 = p->next` before it. *)
let hold_place supply ({ root; projections } as at) =
  match split_at_pointer projections with
  | None ->
      let+ projections = all (List.map (hold_projection supply) projections) in
      { root; projections }
  | Some (to_pointer, from_pointer) ->
      let* pointer = hold supply (Load { at with projections = to_pointer }) in
      let* pointer = place supply pointer in
      let+ steps = all (List.map (hold_projection supply) from_pointer) in
      project pointer steps

let hold_if_writes ~later hold value =
  if later.writes then
    let* value = value in
    hold value
  else value

let both ~hold first second =
  let* first = hold_if_writes ~later:second hold first in
  let+ second = second in
  (first, second)

(* From the last to the first, so that [later] is all that comes after an
   operand. *)
let in_order supply operands =
  let add operand later =
    let+ operand, later = both ~hold:(hold supply) operand later in
    operand :: later
  in
  List.fold_right add operands (pure [])
