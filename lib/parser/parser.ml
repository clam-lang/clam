open Machinery
open Grammar_intf

exception Stuck = Machinery.Stuck

module rec Ty : TYPES = Types.Make (Ex) (De)
and Ex : EXPR = Expr.Make (Ty)
and De : DECL = Decl.Make (Ty) (Ex) (St)
and St : STMT = Stmt.Make (Ex) (De)

let file st =
  let m = open_ st in
  while not (at_eof st) do
    if De.declaration_first st then De.declaration st ~level:File_level
    else junk st "a declaration"
  done;
  finish st m Cst.File

let parse_file tokens =
  let st = make tokens in
  file st;
  (build st, diagnostics st)
