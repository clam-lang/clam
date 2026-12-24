open Machinery
open Grammar_intf
module C = Cst

let at_attributes st = at st Token.LBracket && nth st 1 = Token.LBracket
let attribute_first k = is_ident k || is_keyword k

let fallthrough_attribute st =
  error st ~label:"an attribute"
    "falling into the next case must be written as the statement `fallthrough;`"

(* The name of an attribute, after its prefix if it has one. C23's
   `fallthrough` is a statement here, so as an attribute it is reported
   wherever attributes are read. *)
let attribute_name st =
  let kind =
    if at st Token.Fallthrough then (
      fallthrough_attribute st;
      C.ErrorTree)
    else C.Attr
  in
  advance st;
  kind

let prefixed_name st =
  advance_n st 2;
  if attribute_first (nth st 0) then attribute_name st
  else (
    expected st "an attribute name";
    C.Attr)

(* `name`, `prefix::name`, either with balanced tokens in parentheses. *)
let attribute st =
  let m = open_ st in
  let kind =
    if nth st 1 = Token.ColonColon then prefixed_name st else attribute_name st
  in
  if at st Token.LParen then (
    let args = open_ st in
    balanced st;
    finish st args C.AttrArgs);
  finish st m kind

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
