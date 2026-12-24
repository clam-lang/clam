open Machinery
module C = Cst

let application_in_path st =
  let m = open_ st in
  error st ~label:"after a functor application"
    ~notes:[ "bind the application first: `module m = f(a);`" ]
    "whether a functor application may be used in a path is not decided yet";
  advance st;
  if is_ident (nth st 0) then advance st;
  while at st Token.ColonColon && is_ident (nth st 1) do
    advance_n st 2
  done;
  finish st m C.ErrorTree

let application_as_argument st start ~first =
  let m = open_before st start in
  balanced st;
  error_at st
    (span_of st { first; last = position st })
    ~label:"a functor application"
    ~notes:[ "bind the application first: `module m = f(a);`" ]
    "whether a functor application may be an argument is not decided yet";
  finish st m C.ErrorTree
