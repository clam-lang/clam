module Symbols = Symbol.Map

type state = {
  values : Interface.t;
  mutable next : int;  (** the next index of a local or a label *)
  mutable locals : Core.local Symbols.t;
  mutable used : Interface.t;  (** the top-level names used so far *)
}

type lowered = { before : Core.stmt list; value : Core.expr }
(** An expression's effects, then its value. *)

let ty : Ty.t -> Core.ty = function
  | Int -> Int32
  | Bool -> Bool
  | Void -> failwith "a value of type void"
  | Error -> failwith "a type that was reported reached Lower"

let result_ty : Ty.t -> Core.ty option = function
  | Void -> None
  | (Int | Bool | Error) as t -> Some (ty t)

let fresh st =
  let index = st.next in
  st.next <- index + 1;
  index

let new_local st name ty : Core.local = { index = fresh st; name; ty }
let temporary st ty = new_local st "tmp" ty

let bind st symbol t =
  let local = new_local st (Symbol.name symbol) (ty t) in
  st.locals <- Symbols.add symbol local st.locals;
  local

let global_of symbol (value : Interface.value) : Core.global =
  match value.linkage with
  | Native -> Native symbol
  | C_symbol -> C_symbol (Symbol.name symbol)

let global st symbol =
  match Symbols.find_opt symbol st.values with
  | None -> failwith "a symbol with no declaration"
  | Some value ->
      st.used <- Symbols.add symbol value st.used;
      global_of symbol value

let place st symbol : Core.place =
  match Symbols.find_opt symbol st.locals with
  | Some local -> Local_place local
  | None -> Global_place (global st symbol)

let read : Core.place -> Core.expr = function
  | Local_place local -> Local local
  | Global_place global -> Global global

let constant : Typed.constant -> Core.constant = function
  | Int_value n -> Int32_value n
  | Bool_value b -> Bool_value b

(* Expressions *)

let pure value = { before = []; value }

(* Hold a value in a temporary, so that later effects do not change it. *)
let hold st ty { before; value } =
  match value with
  | Core.Constant _ -> { before; value }
  | _ ->
      let local = temporary st ty in
      {
        before = before @ [ Core.Declare (local, Some value) ];
        value = Local local;
      }

(* Expressions evaluated one after another: a value is held when a later one
   has effects. *)
let in_order st operands =
  let step (ty, lowered) (effects_follow, rest) =
    let lowered = if effects_follow then hold st ty lowered else lowered in
    let has_effects = not (List.is_empty lowered.before) in
    (effects_follow || has_effects, lowered :: rest)
  in
  let _, operands = List.fold_right step operands (false, []) in
  ( List.concat_map (fun operand -> operand.before) operands,
    List.map (fun operand -> operand.value) operands )

let truth : Typed.expr -> Core.expr -> Core.expr =
 fun typed value ->
  match typed.ty with Int -> Is_nonzero value | Bool | Void | Error -> value

let rec expr st (e : Typed.expr) =
  match e.desc with
  | Int n -> pure (Constant (Int32_value n))
  | Bool b -> pure (Constant (Bool_value b))
  | Variable symbol -> pure (read (place st symbol))
  | Negate operand ->
      map (expr st operand) (fun value ->
          Core.Arith (Sub, Constant (Int32_value 0), value))
  | Bit_not operand -> map (expr st operand) (fun value -> Core.Bit_not value)
  | Not operand -> map (condition st operand) (fun value -> Core.Not value)
  | Arith (op, a, b) -> binary st a b (fun a b -> Core.Arith (op, a, b))
  | Compare (op, a, b) -> binary st a b (fun a b -> Core.Compare (op, a, b))
  | And (a, b) ->
      select st Core.Bool (condition st a) ~then_:(condition st b)
        ~else_:(pure (Constant (Bool_value false)))
  | Or (a, b) ->
      select st Core.Bool (condition st a)
        ~then_:(pure (Constant (Bool_value true)))
        ~else_:(condition st b)
  | Conditional { condition = c; then_; else_ } ->
      select st (ty e.ty) (condition st c) ~then_:(expr st then_)
        ~else_:(expr st else_)
  | Step { variable; direction; value } -> step st e.ty variable direction value
  | Call { callee; args } ->
      let result = temporary st (ty e.ty) in
      {
        before = call st ~result:(Some result) callee args;
        value = Local result;
      }
  | Invalid -> failwith "an expression that was reported reached Lower"

and map { before; value } (f : Core.expr -> Core.expr) =
  { before; value = f value }

and binary st a b (f : Core.expr -> Core.expr -> Core.expr) =
  match
    in_order st [ (operand_ty a, expr st a); (operand_ty b, expr st b) ]
  with
  | before, [ a; b ] -> { before; value = f a b }
  | _ -> failwith "two operands became another number"

and operand_ty (e : Typed.expr) = ty e.ty
and condition st e = map (expr st e) (truth e)

(* Only the selected side is evaluated, so its effects go in a branch. *)
and select st ty condition ~then_ ~else_ =
  match (then_.before, else_.before) with
  | [], [] ->
      map condition (fun condition ->
          Core.Select { condition; then_ = then_.value; else_ = else_.value })
  | _ ->
      let result = temporary st ty in
      let side { before; value } =
        before @ [ Core.Assign (Local_place result, value) ]
      in
      let choose =
        Core.If
          {
            condition = condition.value;
            then_ = side then_;
            else_ = side else_;
          }
      in
      {
        before = condition.before @ [ Declare (result, None); choose ];
        value = Local result;
      }

and step st t variable direction value =
  let place = place st variable in
  let op : Operator.arith = match direction with Up -> Add | Down -> Sub in
  let change by_place =
    Core.Assign (place, Arith (op, by_place, Constant (Int32_value 1)))
  in
  let kept = temporary st (ty t) in
  match value with
  | Before ->
      {
        before = [ Declare (kept, Some (read place)); change (Local kept) ];
        value = Local kept;
      }
  | After -> { before = [ change (read place) ]; value = read place }

and call st ~result callee args : Core.stmt list =
  let before, args =
    args |> List.map (fun e -> (operand_ty e, expr st e)) |> in_order st
  in
  before @ [ Call { result; callee = global st callee; args } ]

(* An expression whose value is not used, which may have none. *)
let rec effects st (e : Typed.expr) : Core.stmt list =
  match (e.ty, e.desc) with
  | Void, Call { callee; args } -> call st ~result:None callee args
  | Void, Conditional { condition = c; then_; else_ } ->
      let { before; value } = condition st c in
      before
      @ [
          If
            {
              condition = value;
              then_ = effects st then_;
              else_ = effects st else_;
            };
        ]
  | _ -> (
      let { before; value } = expr st e in
      match value with
      | Constant _ | Local _ | Global _ -> before
      | _ -> before @ [ Discard value ])

(* Statements *)

(* A variable is in scope in its own initializer, so it is declared before an
   initializer that has it. *)
let local st ({ symbol; ty; initializer_ } : Typed.local) : Core.stmt list =
  let local = bind st symbol ty in
  match initializer_ with
  | None -> [ Declare (local, None) ]
  | Some e ->
      let { before; value } = expr st e in
      (Core.Declare (local, None) :: before)
      @ [ Assign (Local_place local, value) ]

let header_with value_of st ({ declared; condition } : Typed.header) =
  let declared = List.concat_map (local st) declared in
  let { before; value } = value_of st condition in
  (declared @ before, value)

let header = header_with condition

(* A `switch` is on the value itself. *)
let switched = header_with expr

let assign st target op (value : Typed.expr) : Core.stmt list =
  let place = place st target in
  match op with
  | None ->
      let { before; value } = expr st value in
      before @ [ Assign (place, value) ]
  | Some op ->
      let old : Typed.expr = { desc = Variable target; ty = value.ty } in
      let { before; value } =
        binary st old value (fun a b -> Core.Arith (op, a, b))
      in
      before @ [ Assign (place, value) ]

(* Where `break` and `continue` lead. *)

module Labels = Map.Make (Int)

type exits = { leave : Core.label; continue : Core.label option }
(** [continue] is [None] for a `switch`. *)

let new_label st = Core.Label (fresh st)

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
  | Declare _ | Assign _ | Call _ | Discard _ | Return _ -> false

(* A block that can be left early, if anything in it does so. *)
let labeled label body : Core.stmt list =
  if breaks label body then [ Labeled (label, body) ] else body

let leave_unless label condition : Core.stmt =
  If { condition; then_ = []; else_ = [ Break label ] }

let rec stmt st exits : Typed.stmt -> Core.stmt list = function
  | Local l -> local st l
  | Assign { target; op; value } -> assign st target op value
  | Expr e -> effects st e
  | Return None -> [ Return None ]
  | Return (Some e) ->
      let { before; value } = expr st e in
      before @ [ Return (Some value) ]
  | Block body -> [ Block (stmts st exits body) ]
  | If { header = h; then_; else_ } ->
      let before, condition = header st h in
      let then_ = stmts st exits then_ in
      let else_ = stmts st exits else_ in
      [ Block (before @ [ If { condition; then_; else_ } ]) ]
  | While { label; header = h; body } ->
      let before leave =
        let before, condition = header st h in
        before @ [ leave_unless leave condition ]
      in
      [ loop st exits label ~before ~body ~after:(fun _ -> []) ]
  | Do { label; body; condition = c } ->
      let after leave =
        let { before; value } = condition st c in
        before @ [ leave_unless leave value ]
      in
      [ loop st exits label ~before:(fun _ -> []) ~body ~after ]
  | For { label; init; condition = c; step; body } ->
      let init = stmts st exits init in
      let before leave =
        match c with
        | None -> []
        | Some c ->
            let { before; value } = condition st c in
            before @ [ leave_unless leave value ]
      in
      let after _ = stmts st exits step in
      [ Block (init @ [ loop st exits label ~before ~body ~after ]) ]
  | Switch { label; header = h; clauses } -> [ switch st exits label h clauses ]
  | Break label -> [ Break (find label exits).leave ]
  | Continue label -> [ Break (continue label exits) ]
  | Invalid_stmt -> failwith "a statement that was reported reached Lower"

and stmts st exits list = List.concat_map (stmt st exits) list

(* [before] and [after] are what each iteration does around the body, given the
   label that leaves the loop. A `continue` leaves the body alone. *)
and loop st exits label ~before ~body ~after : Core.stmt =
  let leave = new_label st in
  let continue = new_label st in
  let before = before leave in
  let exits = add label { leave; continue = Some continue } exits in
  let body = labeled continue (stmts st exits body) in
  Loop { label = leave; body = before @ body @ after leave }

(* Each clause has a block around the ones before it and the [Switch], and its
   body comes after that block:
   {v
     leave: { second: { first: { switch ... } body of first; break leave } body of second }
   v} *)
and switch st exits label h clauses : Core.stmt =
  let leave = new_label st in
  let exits = add label { leave; continue = None } exits in
  let before, value = switched st h in
  let clauses =
    List.map
      (fun ({ cases; body; ending } : Typed.clause) ->
        let entry = new_label st in
        (entry, cases, clause_body st exits leave body ending))
      clauses
  in
  let dispatch : Core.stmt =
    Switch
      {
        value;
        cases =
          clauses
          |> List.map (fun (entry, cases, _) -> (constants cases, entry))
          |> List.filter (fun (constants, _) -> not (List.is_empty constants));
        default = default_of leave clauses;
      }
  in
  let enter inner (entry, _, body) = Core.Labeled (entry, inner) :: body in
  Labeled (leave, before @ List.fold ~init:[ dispatch ] enter clauses)

and clause_body st exits leave body ending : Core.stmt list =
  let body = Core.Block (stmts st exits body) in
  match (ending : Typed.ending) with
  | Leaves -> [ body; Break leave ]
  | Falls_through -> [ body ]

and constants cases =
  cases
  |> List.filter_map (function
    | Typed.Value value -> Some (constant value)
    | Default -> None)

and default_of leave clauses =
  let has_default (_, cases, _) =
    List.exists (function Typed.Default -> true | Value _ -> false) cases
  in
  match List.find_opt has_default clauses with
  | Some (entry, _, _) -> entry
  | None -> leave

(* Declarations *)

let param st ({ symbol; ty = t } : Typed.param) =
  match symbol with
  | Some symbol -> bind st symbol t
  | None -> new_local st "unnamed" (ty t)

let function_ st ({ symbol; params; result; body } : Typed.fn) : Core.fn =
  ignore (global st symbol);
  let params = List.map (param st) params in
  let body = stmts st Labels.empty body in
  { symbol; params; result = result_ty result; body }

let variable st ({ symbol; value } : Typed.variable) : Core.variable =
  ignore (global st symbol);
  { symbol; value = constant value }

let import symbol (value : Interface.value) : Core.import =
  let global = global_of symbol value in
  match value.kind with
  | Variable t -> Import_variable (global, ty t)
  | Function { params; result } ->
      Import_function
        (global, { params = List.map ty params; result = result_ty result })

let run ~values ({ functions; variables } : Typed.t) : Core.t =
  let st =
    { values; next = 0; locals = Symbols.empty; used = Interface.empty }
  in
  let variables = List.map (variable st) variables in
  let functions = List.map (function_ st) functions in
  let imports =
    Symbols.bindings st.used
    |> List.map (fun (symbol, value) -> import symbol value)
  in
  { imports; variables; functions }
