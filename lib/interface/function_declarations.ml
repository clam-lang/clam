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

(* Declarations agree *)

let constexpr_agrees name span ~(earlier : constexpr) ~(later : constexpr) =
  match (earlier, later) with
  | Constexpr, Not_constexpr | Not_constexpr, Constexpr ->
      [ constexpr_differs name span ~later ]
  | Constexpr, Constexpr | Not_constexpr, Not_constexpr -> []

type param_difference =
  | Restrict_differs of { earlier : Ty.aliasing }
  | Name_differs of { earlier : string option; later : string option }

type numbered_difference = { position : int; difference : param_difference }

let param_differences ~(earlier : declared_param) ~(later : declared_param) =
  let restrict =
    match (earlier.aliasing, later.aliasing) with
    | Restrict, May_alias | May_alias, Restrict ->
        [ Restrict_differs { earlier = earlier.aliasing } ]
    | Restrict, Restrict | May_alias, May_alias -> []
  in
  let names =
    if Option.equal String.equal earlier.name later.name then []
    else [ Name_differs { earlier = earlier.name; later = later.name } ]
  in
  restrict @ names

let param_agrees name ~earlier ~later ~first_at ~at =
  param_differences ~earlier ~later
  |> List.map (function
    | Restrict_differs { earlier } ->
        restrict_differs name at ~earlier ~first_at
    | Name_differs { earlier; later = _ } ->
        name_differs name at ~earlier ~first_at)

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

let first_of = function first :: _ -> Some first | [] -> None

let first_param_difference ~(earlier : function_) ~(later : function_) =
  match (earlier.params, later.params) with
  | Declared_in_clam earlier, Declared_in_clam later
    when List.compare_lengths earlier later = 0 ->
      List.combine earlier later
      |> List.mapi (fun index (earlier, later) ->
          param_differences ~earlier ~later
          |> List.map (fun difference -> { position = index + 1; difference }))
      |> List.concat |> first_of
  | Declared_in_clam _, Declared_in_clam _ | Declared_in_c, _ | _, Declared_in_c
    ->
      None
