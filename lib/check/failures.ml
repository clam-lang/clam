open Typed

type t = { at : Source.Span.t; undefined : Constant.undefined }

let failure at = function
  | Error (Constant.Undefined undefined) -> [ { at; undefined } ]
  | Ok _ | Error (Not_constant | Forbidden _ | Already_reported | Call_failed _)
    ->
      []

(* The failures of an operation. If an operand has one, that is the mistake, and
   the operation is not looked at: in `(1 / 0) + 1` only the `/` is reported. *)
let first operands own = match operands with [] -> own () | _ :: _ -> operands

let known e =
  match Constant.eval e with
  | Ok value -> Some (Constant.truth value)
  | Error _ -> None

let constant e = Result.to_option (Constant.eval e)

(* An operation such as `x / 0`, which has no value but is sure to fail. *)
let with_one_known ty op ~lhs ~rhs ~at =
  Constant.undefined_with ty op ~lhs ~rhs
  |> Option.map (fun undefined -> { at; undefined })
  |> Option.to_list

let rec expr (e : expr) =
  match e.kind with
  | Int _ | Floating _ | Bool _ | Null | Text _ | Function _ | Zeroes | Invalid
    ->
      []
  | Load { place = p; _ } | Address_of p | Step { target = { place = p; _ }; _ }
    ->
      place p
  | Member_of { value = operand; _ }
  | Coerce operand
  | Bit_not operand
  | Not operand
  | Length_of operand
  | Pointer_of operand ->
      expr operand
  | Members { values; _ } | Slice_literal { values; _ } ->
      List.concat_map expr values
  | Case_of { payload; _ } -> option payload
  | Call { callee; args } -> List.concat_map expr (callee :: args)
  | Compare { lhs; rhs; op = _ } -> expr lhs @ expr rhs
  | Convert { value; at }
  | In_range { value; at; _ }
  | To_enum { value; at; _ }
  | Negate { operand = value; at }
  | Assert_present { pointer = value; at } ->
      first (expr value) (fun () -> failure at (Constant.eval e))
  | Arith { op; lhs; rhs; at } ->
      first
        (expr lhs @ expr rhs)
        (fun () ->
          match failure at (Constant.eval e) with
          | [] ->
              with_one_known e.ty op ~lhs:(constant lhs) ~rhs:(constant rhs) ~at
          | found -> found)
  | Logical_and (a, b) -> expr a @ if known a = Some false then [] else expr b
  | Logical_or (a, b) -> expr a @ if known a = Some true then [] else expr b
  | Conditional { condition; then_; else_ } ->
      expr condition
      @ selected condition
          ~then_:(fun () -> expr then_)
          ~else_:(fun () -> expr else_)
  | Null_coalesce { value; default } ->
      expr value @ if known value = Some true then [] else expr default
  | Element_of { array; index; at } ->
      let own () =
        match array.ty with
        | Array { length; _ } -> position index ~at_most:(length - 1) ~at
        | _ -> []
      in
      first (expr array @ expr index) own
  | Part { base; low; high; at } ->
      first
        (sequence base @ option low @ option high)
        (fun () -> part base low high ~at)

and option e = Option.fold ~none:[] ~some:expr e

and selected condition ~then_ ~else_ =
  match known condition with
  | Some true -> then_ ()
  | Some false -> else_ ()
  | None -> then_ () @ else_ ()

and position index ~at_most ~at = failure at (Constant.position index ~at_most)

and place = function
  | Variable _ -> []
  | Deref pointer -> expr pointer
  | Member (inner, _) -> place inner
  | Element { base; index; at } ->
      first
        (sequence base @ expr index)
        (fun () ->
          match base with
          | In_array { length; _ } -> position index ~at_most:(length - 1) ~at
          | In_slice _ -> position index ~at_most:max_int ~at
          | At_pointer _ -> [])

and sequence = function
  | In_array { place = p; _ } -> place p
  | In_slice e | At_pointer e -> expr e

(* The bounds of `xs[low..high]`. [high] can be at most the length, and [low] at
   most [high] if that is known: `ys[3..2]` fails for every slice `ys`. The length
   of a slice is not known here. *)
and part base low high ~at =
  let length =
    match base with
    | In_array { length; _ } -> length
    | In_slice _ | At_pointer _ -> max_int
  in
  let bound e ~at_most = Option.fold ~none:[] ~some:(position ~at_most ~at) e in
  first (bound high ~at_most:length) (fun () ->
      let high =
        Option.and_then
          (fun high ->
            Constant.position high ~at_most:length |> Result.to_option)
          high
      in
      bound low ~at_most:(Option.value high ~default:length))

let local ({ initializer_; _ } : local) = option initializer_

let header { declared; condition } =
  List.concat_map local declared @ expr condition

let compound ({ op; at; computed_in; _ } : compound) (value : expr) =
  with_one_known computed_in op ~lhs:None ~rhs:(constant value) ~at

let rec stmt ({ kind; _ } : stmt) =
  match kind with
  | Local l -> local l
  | Assign { target; compound = c; value } ->
      place target.place
      @ first (expr value) (fun () ->
          Option.fold ~none:[] ~some:(fun c -> compound c value) c)
  | Expr e -> expr e
  | Return { value; deferred } -> option value @ stmts deferred
  | Block body -> stmts body
  | If { header = h; then_; else_ } ->
      header h
      @ selected h.condition
          ~then_:(fun () -> stmts then_)
          ~else_:(fun () -> stmts else_)
  | While { header = h; body; _ } ->
      header h @ if known h.condition = Some false then [] else stmts body
  | Do { body; condition; _ } -> stmts body @ expr condition
  | For { init; condition; step; body; _ } ->
      let is_never = Option.and_then known condition = Some false in
      stmts init @ option condition
      @ if is_never then [] else stmts body @ stmts step
  | Loop { body; _ } -> stmts body
  | Switch { header = h; clauses; _ } ->
      header h
      @ List.concat_map (fun ({ body; _ } : clause) -> stmts body) clauses
  | Break _ | Continue _ | Invalid_stmt -> []

and stmts body = List.concat_map stmt body

(* A deferred statement is in the body once for each exit. *)
let in_function ({ body; _ } : fn) = List.sort_uniq compare (stmts body)
