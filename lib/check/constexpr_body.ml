open Typed

(* A name in the body that may not be there, and where. *)
type use = Called of Symbol.t | Named of Symbol.t
type found = { at : Source.Span.t; use : use }

let rec expr (e : expr) =
  match e.kind with
  | Int _ | Floating _ | Bool _ | Null | Text _ | Function _ | Zeroes | Invalid
    ->
      []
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
      { at = span; use = Called symbol } :: List.concat_map expr args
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
  | Variable symbol -> [ { at; use = Named symbol } ]
  | Deref pointer -> expr pointer
  | Member (inner, _) -> place at inner
  | Element { base; index; _ } -> sequence at base @ expr index

and sequence at = function
  | In_array { place = p; _ } -> place at p
  | In_slice e | At_pointer e -> expr e

let local ({ initializer_; _ } : local) = option initializer_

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
  | Break _ | Continue _ | Invalid_stmt -> []

and stmts body = List.concat_map stmt body

(* A local is not among [values], which has only the names outside of
   functions. *)
let error values { at; use } =
  let kind symbol =
    Symbol.Map.find_opt symbol values
    |> Option.map (fun (value : Interface.value) -> value.kind)
  in
  match use with
  | Called symbol -> (
      match kind symbol with
      | Some (Function { constexpr = Not_constexpr; _ }) ->
          Some (Errors.non_constexpr_in_constexpr at (Symbol.name symbol))
      | Some (Expression _) -> Some (Errors.variable_in_constexpr at)
      | Some (Function { constexpr = Constexpr; _ } | Variable _ | Constant _)
      | None ->
          None)
  | Named symbol -> (
      match kind symbol with
      | Some (Variable _) -> Some (Errors.variable_in_constexpr at)
      | Some (Function _ | Constant _ | Expression _) | None -> None)

let compare_use a b =
  match (a, b) with
  | Called a, Called b | Named a, Named b -> Symbol.compare a b
  | Called _, Named _ -> -1
  | Named _, Called _ -> 1

(* By the place first, so that the errors come in the order of the body. *)
let compare_found a b =
  match Source.Offset.compare a.at.start b.at.start with
  | 0 -> (
      match Source.Offset.compare a.at.stop b.at.stop with
      | 0 -> compare_use a.use b.use
      | order -> order)
  | order -> order

let errors values ({ body; _ } : fn) =
  stmts body |> List.sort_uniq compare_found |> List.filter_map (error values)
