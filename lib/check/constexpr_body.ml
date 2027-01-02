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

let rec expr (e : expr) = typed e.span e.ty :: parts_of e

and parts_of e =
  match e.kind with
  | Int _ | Floating _ | Bool _ | Null | Text _ | Function _ | Zeroes -> []
  | Invalid -> [ { at = e.span; part = Reported } ]
  | Load { place = p; _ } | Address_of p | Step { target = { place = p; _ }; _ }
    ->
      place e.span p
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
      expr operand
  | Members { values; _ } | Slice_literal { values; _ } ->
      List.concat_map expr values
  | Case_of { payload; _ } -> option payload
  | Call { callee = { kind = Function symbol; span; _ }; args } ->
      { at = span; part = Called symbol } :: List.concat_map expr args
  | Call { callee; args } -> List.concat_map expr (callee :: args)
  | Compare { lhs; rhs; _ }
  | Arith { lhs; rhs; _ }
  | Logical_and (lhs, rhs)
  | Logical_or (lhs, rhs)
  | Null_coalesce { value = lhs; default = rhs } ->
      expr lhs @ expr rhs
  | Conditional { condition; then_; else_ } ->
      expr condition @ expr then_ @ expr else_
  | Element_of { array; index; _ } -> expr array @ expr index
  | Part { base; low; high; _ } ->
      sequence e.span base @ option low @ option high

and option e = Option.fold ~none:[] ~some:expr e

(* [at] is the span of the expression that the place is in. *)
and place at = function
  | Variable symbol -> [ { at; part = Named symbol } ]
  | Deref pointer -> pointee pointer :: expr pointer
  | Member (inner, _) -> place at inner
  | Element { base; index; _ } -> sequence at base @ expr index

and sequence at = function
  | In_array { place = p; _ } -> place at p
  | In_slice e | At_pointer e -> pointee e :: expr e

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
    (parts_of e)

let local ({ initializer_; slot; span; _ } : local) =
  typed span slot.ty :: option initializer_

let header { declared; condition } =
  List.concat_map local declared @ expr condition

let rec stmt ({ kind; span } : stmt) =
  match kind with
  | Local l -> local l
  | Assign { target; value; _ } -> place span target.place @ expr value
  | Expr e -> expr e
  | Return { value; deferred } -> option value @ stmts deferred
  | Block body | Loop { body; _ } -> stmts body
  | If { header = h; then_; else_ } -> header h @ stmts then_ @ stmts else_
  | While { header = h; body; _ } -> header h @ stmts body
  | Do { body; condition; _ } -> stmts body @ expr condition
  | For { init; condition; step; body; _ } ->
      stmts init @ option condition @ stmts body @ stmts step
  | Switch { header = h; clauses; _ } ->
      header h
      @ List.concat_map (fun ({ body; _ } : clause) -> stmts body) clauses
  | Invalid_stmt -> [ { at = span; part = Reported } ]
  | Break _ | Continue _ -> []

and stmts body = List.concat_map stmt body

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
  let header =
    result :: List.map (fun ({ slot; _ } : param) -> slot.ty) params
    |> List.map (typed span)
  in
  let found = header @ stmts body in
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
