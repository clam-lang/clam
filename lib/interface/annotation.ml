module Diagnostic = Source.Diagnostic

let alignas list =
  list |> List.filter_map Ast.span
  |> List.map (fun span -> Diagnostic.not_implemented span "`alignas` is")
