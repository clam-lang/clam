open Ast
module Diagnostic = Source.Diagnostic

type param_of = Declaration_without_body | Function_type

let param_label = function
  | Declaration_without_body -> "only the body can see this"
  | Function_type -> "a function type has no body"

let param_message kind = function
  | Declaration_without_body ->
      Format.asprintf
        "`%s` on a parameter has no effect in a declaration without a body" kind
  | Function_type ->
      Format.asprintf "`%s` on a parameter of a function type has no effect"
        kind

let param_qualifier param_of (token : Token.t) =
  Diagnostic.warning token.span ~label:(param_label param_of)
    (param_message (Token.to_string token.kind) param_of)

let result_qualifier (token : Token.t) =
  Diagnostic.warning token.span ~label:"the result is a value, not a place"
    (Format.asprintf "`%s` on the result of a function has no effect"
       (Token.to_string token.kind))

(* The qualifiers written on the type [ty] itself, outermost first: the `const`
   after the `*` in `const int* const p`, and the `const` of
   `const int[4] a`. *)
let rec own_qualifiers : ty -> Token.t list = function
  | Ty_qualified { qualifiers; ty } -> qualifiers @ own_qualifiers ty
  | Ty_array { elem; _ } -> own_qualifiers elem
  | Ty_specifier _ | Ty_pointer _ | Ty_optional _ | Ty_slice _ | Ty_function _
    ->
      []

let is_access (token : Token.t) =
  match token.kind with Const | Volatile -> true | _ -> false

let param param_of written =
  own_qualifiers written |> List.filter is_access
  |> List.map (param_qualifier param_of)

let result written = own_qualifiers written |> List.map result_qualifier
