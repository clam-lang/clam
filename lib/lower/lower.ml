module Build = Core_build
module Symbols = Symbol.Map
open Build
open Lower_type
open State
open Operation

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
      let* value = Expression.rvalue st e in
      write st (place_of_local local) value access.volatility

let locals st list =
  let+ _ = all (List.map (local st) list) in
  ()

(* The condition of a header, after what the header declares. *)
let header st ({ declared; condition = c } : Typed.header) =
  let* () = locals st declared in
  Expression.condition st c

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
      let* at = Expression.place st p in
      let* at = hold_place st.supply at in
      match volatility with
      | Stable -> pure { at; read_from = at }
      | Volatile ->
          let* copy = read st at volatility in
          let+ read_from = Build.place st.supply copy in
          { at; read_from })
  | _ ->
      let+ at = Expression.place_of st e in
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
      let+ selector = Expression.operand st on in
      { selector; union = None }

(* The place is found before the right side is evaluated. *)
let assign st
    ({ place = target; slot = { access = { volatility; _ }; _ } } :
      Typed.accessed) compound (value : Typed.expr) =
  let hold_target = hold_place st.supply in
  match (compound : Typed.compound option) with
  | None ->
      let place = Expression.place st target in
      let right = Expression.rvalue st value in
      let* place, right = both ~hold:hold_target place right in
      write st place right volatility
  | Some { op; at; target_ty; computed_in } ->
      let place = Expression.place st target in
      let right = Expression.operand st value in
      let* place = before ~later:right hold_target place in
      let old =
        let* old = read st place volatility in
        let* old = convert st target_ty computed_in (use old) ~at in
        Build.operand st.supply old
      in
      let* old, right = both ~hold:(hold st.supply) old right in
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
  | Expr e -> Build.stmts (Expression.effects st e)
  | Return { value = None; deferred } ->
      stmts st exits deferred @ [ made st (Return (Constant Constant.nothing)) ]
  | Return { value = Some e; deferred } -> return_value st exits e deferred
  | Block body -> Block.block st (stmts st exits body)
  | If { header; then_; else_ } ->
      let leave = label st.supply in
      Block.block st
        (Block.labeled st leave (chain st exits leave header then_ else_))
  | While { label; header = h; body } ->
      let before leave = leave_unless st leave (header st h) in
      loop st exits label ~before ~body ~after:(fun _ -> [])
  | Do { label; body; condition = c } ->
      let after leave = leave_unless st leave (Expression.condition st c) in
      loop st exits label ~before:(fun _ -> []) ~body ~after
  | For { label; init; condition = c; step; body } ->
      let init = stmts st exits init in
      let before leave =
        match c with
        | None -> []
        | Some c -> leave_unless st leave (Expression.condition st c)
      in
      let after _ = stmts st exits step in
      Block.block st (init @ loop st exits label ~before ~body ~after)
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
  let then_ = Block.scope (stmts st exits then_) in
  let choose then_ else_ =
    Build.stmts
      (let* condition = condition in
       emit st.supply (If { condition; then_; else_ }))
  in
  match else_ with
  | [ { Typed.kind = If { header; then_ = next; else_ }; span } ] ->
      let rest = chain (within st span) exits leave header next else_ in
      choose (Block.leaving st leave then_) [] @ rest
  | _ -> choose then_ (Block.scope (stmts st exits else_))

(* What is deferred can change what the value was computed from. *)
and return_value st exits e deferred =
  let returned =
    let value = Expression.operand st e in
    let deferred = of_stmts (stmts st exits deferred) in
    let* value, () = both ~hold:(hold st.supply) value deferred in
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
  let body = Block.labeled st continue (stmts st exits body) in
  let after_declared, after = hoisted (after leave) in
  before_declared @ after_declared
  @ [
      made st
        (Loop { label = leave; body = Block.scope (before @ body @ after) });
    ]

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
        { entry; cases; declared; body = Block.block st (bound @ body) })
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
    | Some at -> Block.or_fail st default dispatch No_case ~at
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
    | Typed.Value value -> Some (Constant.case_value value)
    | Case { index; _ } ->
        Some (Integer_value { ty = tag_of st t; value = Z.of_int index })
    | Default -> None)

let param st ({ symbol; slot = held } : Typed.param) =
  let slot = slot held in
  match symbol with
  | Some symbol -> bind st symbol slot
  | None -> Build.variable st.supply None slot

let function_ st
    ({ symbol; params; result; body; span; closing_brace } : Typed.fn) : Core.fn
    =
  ignore (global st symbol);
  let params = List.map (param st) params in
  let body = Block.scope (stmts st Labels.empty body) in
  { symbol; params; result = ty result; body; span; closing_brace }

let variable st ({ symbol; value; span } : Typed.variable) : Core.variable =
  let _, slot = global_variable st symbol in
  {
    symbol;
    slot;
    value = Constant.static st (Core_type.drop_outer_restrict slot.ty) value;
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
  let shared = State.create module_ ~interface ~structs ~text ~next_index in
  let adts = Body_id.Map.mapi adt structs in
  let variables =
    List.map
      (fun (v : Typed.variable) -> variable (start shared v.span) v)
      variables
  in
  let arrays = State.arrays shared in
  let functions =
    List.map (fun (f : Typed.fn) -> function_ (start shared f.span) f) functions
  in
  let used = Symbols.bindings (State.used shared) in
  let imports =
    used
    |> List.filter_map (fun (symbol, value) -> import symbol value)
    |> List.append (List.map import_array arrays)
  in
  let headers = List.filter_map (fun (_, value) -> header value) used in
  { file; adts; imports; headers; variables = arrays @ variables; functions }
