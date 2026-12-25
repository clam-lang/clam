open Ast
module Diagnostic = Source.Diagnostic

let not_implemented what nodes =
  nodes |> List.filter_map span
  |> List.map (fun span -> Diagnostic.not_implemented span what)

(* As in C23, a standard attribute can also be written with `__` around it. *)
let is_fallthrough attr =
  match (Attr.prefix attr, Option.bind (Attr.name attr) Token.name) with
  | None, Some ("fallthrough" | "__fallthrough__") -> true
  | (None | Some _), _ -> false

let fallthroughs specs =
  List.concat_map Attr_spec.attrs specs |> List.filter is_fallthrough

let others specs =
  let is_other spec =
    match Attr_spec.attrs spec with
    | [] -> true
    | attrs -> not (List.for_all is_fallthrough attrs)
  in
  not_implemented "attributes are" (List.filter is_other specs)

let misplaced_fallthrough span =
  Diagnostic.error span ~label:"not the last statement before another case"
    "misplaced `[[fallthrough]]`"

let fallthrough_arguments span =
  Diagnostic.error span ~label:"unexpected arguments"
    "`[[fallthrough]]` takes no arguments"

let attributes specs =
  others specs
  @ (fallthroughs specs |> List.filter_map span
    |> List.map misplaced_fallthrough)

type declaration = Fallthrough of Source.Span.t | Nothing

let declaration decl =
  let specs = Attr_decl.attributes decl in
  let fallthroughs = fallthroughs specs in
  let with_arguments =
    fallthroughs
    |> List.filter (fun attr -> Option.is_some (Attr.arguments attr))
    |> List.filter_map span
  in
  let meaning =
    match List.find_map span fallthroughs with
    | Some span -> Fallthrough span
    | None -> Nothing
  in
  (meaning, others specs @ List.map fallthrough_arguments with_arguments)

let alignas list = not_implemented "`alignas` is" list
