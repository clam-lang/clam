open Typed

type body = Complete | Has_reported_part
type t = { errors : Source.Diagnostic.t list; body : body }

(* What the body has that can be wrong: a name that may not be there, the type
   of an expression, a local variable or what a pointer leads to, and a part
   that has been reported. *)
type part =
  | Called of Symbol.t
  | Named of Symbol.t
  | Has_type of Ty.t
  | Reported

type found = { at : Source.Span.t; part : part }

let typed at ty = { at; part = Has_type ty }

(* Each of these gives the parts of what it is called with, and then [rest]. So
   no list is joined to another, which would copy the parts of `a + b` again for
   each `+` in `a + b + c + d`. *)
let rec expr (e : expr) rest = typed e.span e.ty :: parts_of e rest

and parts_of e rest =
  match e.kind with
  | Int _ | Floating _ | Bool _ | Null | Text _ | Function _ | Zeroes -> rest
  | Invalid -> { at = e.span; part = Reported } :: rest
  | Load { place = p; _ } | Address_of p | Step { target = { place = p; _ }; _ }
    ->
      place e.span p rest
  | Member_of { value = operand; _ }
  | Coerce operand
  | Bit_not operand
  | Not operand
  | Length_of operand
  | Pointer_of operand
  | Convert { value = operand; _ }
  | In_range { value = operand; _ }
  | To_enum { value = operand; _ }
  | Negate { operand; _ }
  | Assert_present { pointer = operand; _ } ->
      expr operand rest
  | Members { values; _ } | Slice_literal { values; _ } -> exprs values rest
  | Case_of { payload; _ } -> option payload rest
  | Call { callee = { kind = Function symbol; span; _ }; args } ->
      { at = span; part = Called symbol } :: exprs args rest
  | Call { callee; args } -> exprs (callee :: args) rest
  | Compare { lhs; rhs; _ }
  | Arith { lhs; rhs; _ }
  | Logical_and (lhs, rhs)
  | Logical_or (lhs, rhs)
  | Null_coalesce { value = lhs; default = rhs } ->
      exprs [ lhs; rhs ] rest
  | Conditional { condition; then_; else_ } ->
      exprs [ condition; then_; else_ ] rest
  | Element_of { array; index; _ } -> exprs [ array; index ] rest
  | Part { base; low; high; _ } ->
      option high rest |> option low |> sequence e.span base

and exprs values rest = List.fold_right expr values rest
and option e rest = Option.fold ~none:rest ~some:(fun e -> expr e rest) e

(* [at] is the span of the expression that the place is in. *)
and place at p rest =
  match p with
  | Variable symbol -> { at; part = Named symbol } :: rest
  | Deref pointer -> pointee pointer :: expr pointer rest
  | Member (inner, _) -> place at inner rest
  | Element { base; index; _ } -> expr index rest |> sequence at base

and sequence at base rest =
  match base with
  | In_array { place = p; _ } -> place at p rest
  | In_slice e | At_pointer e -> pointee e :: expr e rest

(* Of a pointer or a slice, whose own type says nothing of the members of what it
   leads to. *)
and pointee (e : expr) =
  match e.ty with
  | Pointer { pointee = ty; _ } | Slice { element = ty; _ } -> typed e.span ty
  | _ -> failwith "a pointer of another type"

let has_invalid e =
  List.exists
    (fun { part; _ } ->
      match part with
      | Reported -> true
      | Called _ | Named _ | Has_type _ -> false)
    (parts_of e [])

let local ({ initializer_; slot; span; _ } : local) rest =
  typed span slot.ty :: option initializer_ rest

let header { declared; condition } rest =
  List.fold_right local declared (expr condition rest)

let rec stmt ({ kind; span } : stmt) rest =
  match kind with
  | Local l -> local l rest
  | Assign { target; value; _ } -> expr value rest |> place span target.place
  | Expr e -> expr e rest
  | Return { value; deferred } -> stmts deferred rest |> option value
  | Block body | Loop { body; _ } -> stmts body rest
  | If { header = h; then_; else_ } ->
      stmts else_ rest |> stmts then_ |> header h
  | While { header = h; body; _ } -> stmts body rest |> header h
  | Do { body; condition; _ } -> expr condition rest |> stmts body
  | For { init; condition; step; body; _ } ->
      stmts step rest |> stmts body |> option condition |> stmts init
  | Switch { header = h; clauses; _ } ->
      List.fold_right (fun ({ body; _ } : clause) -> stmts body) clauses rest
      |> header h
  | Invalid_stmt -> { at = span; part = Reported } :: rest
  | Break _ | Continue _ -> rest

and stmts body rest = List.fold_right stmt body rest

type name_use = { used_at : Source.Span.t; is_called : bool; symbol : Symbol.t }

(* By the place first, so that the errors come in the order of the body. *)
let compare_name_use a b =
  match Source.Span.compare a.used_at b.used_at with
  | 0 -> (
      match Bool.compare b.is_called a.is_called with
      | 0 -> Symbol.compare a.symbol b.symbol
      | order -> order)
  | order -> order

let name_use { at; part } =
  match part with
  | Called symbol -> Some { used_at = at; is_called = true; symbol }
  | Named symbol -> Some { used_at = at; is_called = false; symbol }
  | Has_type _ | Reported -> None

(* [value] does not know a local, only the names outside of functions. *)
let error ~value { used_at; is_called; symbol } =
  value symbol
  |> Option.and_then (fun ({ kind; _ } : Interface.value) ->
      match kind with
      | Function { constexpr = Not_constexpr; _ } when is_called ->
          Some (Errors.non_constexpr_in_constexpr used_at (Symbol.name symbol))
      | Expression _ when is_called ->
          Some (Errors.variable_in_constexpr used_at)
      | Variable _ when not is_called ->
          Some (Errors.variable_in_constexpr used_at)
      | Function _ | Constant _ | Expression _ | Variable _ -> None)

let check ~value ~has_reported_part ({ params; result; body; span; _ } : fn) =
  let signature =
    result :: List.map (fun ({ slot; _ } : param) -> slot.ty) params
    |> List.map (typed span)
  in
  let found = signature @ stmts body [] in
  let is_reported { part; _ } =
    match part with
    | Reported -> true
    | Has_type ty -> has_reported_part ty
    | Called _ | Named _ -> false
  in
  {
    errors =
      List.filter_map name_use found
      |> List.sort_uniq compare_name_use
      |> List.filter_map (error ~value);
    body =
      (if List.exists is_reported found then Has_reported_part else Complete);
  }
