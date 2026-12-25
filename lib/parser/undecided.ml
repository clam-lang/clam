open Machinery
module C = Cst

let application_undecided st span message =
  error_at st span ~label:"not allowed here"
    ~notes:
      [
        Source.Diagnostic.undecided;
        Help "bind the application first: `module m = f(a);`";
      ]
    message

let application_in_path st =
  let m = open_ st in
  application_undecided st (current st).span
    "a functor application cannot be used in a path";
  advance st;
  if is_ident (nth st 0) then advance st;
  while at st Token.ColonColon && is_ident (nth st 1) do
    advance_n st 2
  done;
  finish st m C.ErrorTree

let application_as_argument st start ~first =
  let m = open_before st start in
  balanced st;
  application_undecided st
    (span_of st { first; last = position st })
    "a functor application cannot be used as an argument";
  finish st m C.ErrorTree
