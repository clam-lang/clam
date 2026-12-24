open Machinery
open Grammar_intf
module C = Cst

let at_attributes st = at st Token.LBracket && nth st 1 = Token.LBracket
let attribute_first k = is_ident k || is_keyword k

(* `name`, `prefix::name`, either with balanced tokens in parentheses. *)
let attribute st =
  let m = open_ st in
  advance st;
  if eat st Token.ColonColon then
    if attribute_first (nth st 0) then advance st
    else expected st "an attribute name";
  if at st Token.LParen then (
    let args = open_ st in
    balanced st;
    finish st args C.AttrArgs);
  finish st m C.Attr

let attribute_specifier st =
  let m = open_ st in
  let outer = current st in
  advance st;
  let inner = current st in
  advance st;
  let rec go () =
    if at st Token.RBracket || at_eof st then ()
    else if eat st Token.Comma then go ()
    else if attribute_first (nth st 0) then (
      attribute st;
      if at st Token.RBracket || eat st Token.Comma then go ()
      else (
        expected st "`,` or `]`";
        after_resync (skip_to_comma st ~close:Token.RBracket)))
    else if list_recovery (nth st 0) then ()
    else (
      skip_expected st "an attribute";
      ignore (skip_to_comma st ~close:Token.RBracket);
      go ())
  and after_resync = function Resynced -> go () | Not_resynced -> () in
  go ();
  expect_closing st Token.RBracket inner;
  expect_closing st Token.RBracket outer;
  finish st m C.AttrSpec

let attributes st =
  if at_attributes st then (
    while at_attributes st do
      attribute_specifier st
    done;
    Attributed)
  else Bare
