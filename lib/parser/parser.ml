open Machinery
open Grammar_intf

exception Stuck = Machinery.Stuck

(* The parts of the grammar need each other: see [Grammar_intf]. *)
module rec Ty : TYPES = Types.Make (Ex) (De)
and Ex : EXPR = Expr.Make (Ty)
and De : DECL = Decl.Make (Ty) (Ex) (St) (Mo)
and St : STMT = Stmt.Make (Ex) (De)
and Mo : MODULES = Modules.Make (Ty) (Ex) (De)

(* A list of declarations ends at a `}`, as it does in a module. In a file there
   is no `{` for it to close, so it is junk, and the list goes on after it. *)
let file st =
  let m = open_ st in
  while not (at_eof st) do
    De.declaration_list st;
    if at st Token.RBrace then skip_unexpected st "a declaration"
  done;
  finish st m Cst.File

let parse_file tokens =
  let st = make tokens in
  file st;
  (build st, diagnostics st)
