open Ast

let not_implemented what nodes =
  nodes |> List.filter_map span
  |> List.map (fun span -> Source.Diagnostic.not_implemented span what)

let attributes specs = not_implemented "attributes are" specs
let alignas list = not_implemented "`alignas` is" list
