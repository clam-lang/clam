open Interface_intf.Types
open Ast
module Diagnostic = Source.Diagnostic

type first = In_this_file of Source.Span.t option list | In_the_interface

let param_span p =
  match Param.name p with Some token -> Some token.span | None -> span p

(* Diagnostics *)

let constexpr_differs name span ~later =
  match later with
  | Constexpr ->
      Diagnostic.error span ~label:"the first declaration is not `constexpr`"
        (Format.asprintf
           "`constexpr` declaration of `%s` follows a non-`constexpr` \
            declaration"
           name)
  | Not_constexpr ->
      Diagnostic.error span ~label:"the first declaration is `constexpr`"
        (Format.asprintf
           "non-`constexpr` declaration of `%s` follows a `constexpr` \
            declaration"
           name)

(* Where the first declaration of one parameter is. *)
type first_param =
  | Shown_at of Source.Span.t
  | Not_shown (* one without a span, whose mistake is reported *)
  | In_clmi

(* The first declaration of the parameter, under its own [-----] where it is in
   this file, and in a note where it is in the `.clmi`. *)
let first_declared = function
  | Shown_at span -> ([ (span, "first declared here") ], [])
  | Not_shown -> ([], [])
  | In_clmi ->
      ([], [ Diagnostic.Note "the first declaration is in the `.clmi`" ])

let restrict_differs name span ~(earlier : Ty.aliasing) ~first_at =
  let related, notes = first_declared first_at in
  let label =
    match earlier with
    | Restrict -> "`restrict` in the first declaration"
    | May_alias -> "not `restrict` in the first declaration"
  in
  Diagnostic.error span ~label ~related ~notes
    (Format.asprintf
       "`%s` redeclared with a different `restrict` on a parameter" name)

let name_differs name span ~(earlier : string option) ~first_at =
  let related, notes = first_declared first_at in
  let label =
    match earlier with
    | Some earlier ->
        Format.asprintf "named `%s` in the first declaration" earlier
    | None -> "unnamed in the first declaration"
  in
  Diagnostic.error span ~label ~related ~notes
    (Format.asprintf "`%s` redeclared with a different name for a parameter"
       name)

let param_qualifier_without_effect (token : Token.t) =
  Diagnostic.warning token.span ~label:"only the body can see this"
    (Format.asprintf
       "`%s` on a parameter has no effect in a declaration without a body"
       (Token.to_string token.kind))

let result_qualifier_without_effect (token : Token.t) =
  Diagnostic.warning token.span ~label:"the result is a value, not a place"
    (Format.asprintf "`%s` on the result of a function has no effect"
       (Token.to_string token.kind))

(* Declarations agree *)

let constexpr_agrees name span ~(earlier : constexpr) ~(later : constexpr) =
  match (earlier, later) with
  | Constexpr, Not_constexpr | Not_constexpr, Constexpr ->
      [ constexpr_differs name span ~later ]
  | Constexpr, Constexpr | Not_constexpr, Not_constexpr -> []

let param_agrees name ~(earlier : declared_param) ~(later : declared_param)
    ~first_at ~at =
  let restrict =
    match (earlier.aliasing, later.aliasing) with
    | Restrict, May_alias | May_alias, Restrict ->
        [ restrict_differs name at ~earlier:earlier.aliasing ~first_at ]
    | Restrict, Restrict | May_alias, May_alias -> []
  in
  let names =
    if Option.equal String.equal earlier.name later.name then []
    else [ name_differs name at ~earlier:earlier.name ~first_at ]
  in
  restrict @ names

(* The types of the two declarations agree, so that they have as many
   parameters, unless one of them has a parameter whose type is reported:

     int f(void);          void is not implemented, and f has an unknown parameter
     int f() { return 1; }

   Nothing is said of the parameters then. *)
let params_agree name span ~earlier ~later ~first ~params_at =
  let first_at =
    match first with
    | In_this_file spans ->
        List.map
          (Option.fold ~none:Not_shown ~some:(fun span -> Shown_at span))
          spans
    | In_the_interface -> List.map (fun _ -> In_clmi) earlier
  in
  if List.compare_lengths earlier later <> 0 then []
  else
    List.map2
      (fun (earlier, first_at) (later, at) ->
        param_agrees name ~earlier ~later ~first_at
          ~at:(Option.value at ~default:span))
      (List.combine earlier first_at)
      (List.combine later params_at)
    |> List.concat

let disagreements name span ~(earlier : function_) ~first ~(later : function_)
    ~params_at =
  let params =
    match (earlier.params, later.params) with
    | Declared_in_clam earlier, Declared_in_clam later ->
        params_agree name span ~earlier ~later ~first ~params_at
    | Declared_in_c, _ | _, Declared_in_c -> []
  in
  constexpr_agrees name span ~earlier:earlier.constexpr ~later:later.constexpr
  @ params

(* What has no effect *)

(* The qualifiers written on the type [ty] itself, outermost first: the `const`
   after the `*` in `const int* const p`, and the `const` of
   `const int[4] a`. *)
let rec own_qualifiers : ty -> Token.t list = function
  | Ty_qualified { qualifiers; ty } -> qualifiers @ own_qualifiers ty
  | Ty_array { elem; _ } -> own_qualifiers elem
  | Ty_specifier _ | Ty_pointer _ | Ty_optional _ | Ty_slice _ | Ty_function _
    ->
      []

let written_qualifiers written =
  Type.structure written |> Option.fold ~none:[] ~some:own_qualifiers

let is_access (token : Token.t) =
  match token.kind with Const | Volatile -> true | _ -> false

let param_without_effect written =
  written_qualifiers written |> List.filter is_access
  |> List.map param_qualifier_without_effect

let result_without_effect written =
  written_qualifiers written |> List.map result_qualifier_without_effect
