open Machinery
module C = Cst

let not_named st span message =
  error_at st span ~label:"not allowed here"
    ~notes:[ Help "bind the application first: `module m = f(a);`" ]
    message

let in_path st =
  let m = open_ st in
  not_named st (current st).span
    "a functor application cannot be used in a path";
  advance st;
  if is_ident (nth st 0) then advance st;
  while at st Token.ColonColon && is_ident (nth st 1) do
    advance_n st 2
  done;
  finish st m C.ErrorTree

let as_argument st start ~first =
  let m = open_before st start in
  balanced st;
  not_named st
    (span_of st { first; last = position st })
    "a functor application cannot be used as an argument";
  finish st m C.ErrorTree
