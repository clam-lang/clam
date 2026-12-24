open Ast
module Diagnostic = Source.Diagnostic

let not_implemented node what =
  span node
  |> Option.map (fun span -> Diagnostic.not_implemented span what)
  |> Option.to_list

let basic t =
  match Ty_basic.keywords t |> List.map (fun (k : Token.t) -> k.kind) with
  | [ Int ] | [ Signed ] | [ Signed; Int ] | [ Int; Signed ] -> (Ty.Int, [])
  | [ Bool ] -> (Bool, [])
  | [ Void ] -> (Void, [])
  | keywords ->
      let name = keywords |> List.map Token.to_string |> String.concat " " in
      (Error, not_implemented t (Format.asprintf "the type `%s` is" name))

let unsupported node what = (Ty.Error, not_implemented node what)

let specifier = function
  | Spec_basic t -> basic t
  | Spec_error _ -> (Ty.Error, [])
  | Spec_name t -> unsupported t "named types are"
  | Spec_struct t -> unsupported t "structs and unions are"
  | Spec_enum t -> unsupported t "enums are"
  | Spec_enum_union t -> unsupported t "enum unions are"
  | Spec_tag t -> unsupported t "C tags are"
  | Spec_typeof t -> unsupported t "`typeof` is"

let structure t = function
  | Ty_specifier s -> specifier s
  | Ty_qualified _ -> unsupported t "type qualifiers are"
  | Ty_pointer { suffix; _ } -> unsupported suffix "pointers are"
  | Ty_optional { suffix; _ } -> unsupported suffix "optionals are"
  | Ty_array { suffix; _ } -> unsupported suffix "arrays are"
  | Ty_slice { suffix; _ } -> unsupported suffix "slices are"
  | Ty_function { suffix; _ } -> unsupported suffix "function types are"

let result t =
  Type.structure t |> Option.fold ~none:(Ty.Error, []) ~some:(structure t)

let value t =
  match result t with
  | Ty.Void, _ -> unsupported t "values of type `void` are"
  | converted -> converted
