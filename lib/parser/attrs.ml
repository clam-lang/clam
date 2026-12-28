open Machinery
open Grammar_intf
module C = Cst

let at_attributes st = at st Token.LBracket && nth st 1 = Token.LBracket
let attribute_first k = is_ident k || is_keyword k

let prefixed_name st =
  advance_n st 2;
  if attribute_first (nth st 0) then advance st
  else expected st "an attribute name"

let attribute st =
  let m = open_ st in
  if nth st 1 = Token.ColonColon then prefixed_name st else advance st;
  if at st Token.LParen then (
    let args = open_ st in
    balanced st;
    finish st args C.AttrArgs);
  finish st m C.Attr

(* What is between `[[` and `]]`. C23 allows an entry to be empty, as in
   `[[a,]]`, so this is not a [delimited] list. *)
let attribute_list st =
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
  go ()

let attribute_specifier st =
  let m = open_ st in
  bracketed st (fun st -> bracketed st attribute_list);
  finish st m C.AttrSpec

let attributes st =
  if at_attributes st then (
    while at_attributes st do
      attribute_specifier st
    done;
    Attributed)
  else Bare
