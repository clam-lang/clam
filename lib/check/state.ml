module Diagnostic = Source.Diagnostic
module Symbols = Symbol.Map

type t = {
  resolved : Resolve.t;
  values : Interface.t;
  mutable locals : Ty.t Symbols.t;  (** of every function checked so far *)
  mutable next_label : int;
  mutable diagnostics : Diagnostic.t list;  (** the last one first *)
}

let new_label st =
  let label = st.next_label in
  st.next_label <- label + 1;
  Typed.Label label

let report st diagnostic = st.diagnostics <- diagnostic :: st.diagnostics
let invalid : Typed.expr = { desc = Invalid; ty = Error }
let typed desc ty : Typed.expr = { desc; ty }

(* Report about an expression, and give what stands for it. A node with no
   token is a missing one, which the parser has reported. *)
let reject st e diagnostic =
  Cst.Node.span (Ast.expr_syntax e)
  |> Option.iter (fun span -> report st (diagnostic span));
  invalid
