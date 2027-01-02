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

let new_attribute name span ~attribute ~first =
  let notes =
    match first with
    | In_this_file _ -> []
    | In_the_interface ->
        [ Diagnostic.Note "the first declaration is in the `.clmi`" ]
  in
  Diagnostic.error span
    ~label:(Format.asprintf "the first declaration is not `%s`" attribute)
    ~notes:(notes @ [ Help "write it on the first declaration" ])
    (Format.asprintf "`%s` redeclared with a new `%s` attribute" name attribute)

(* Declarations agree *)

let constexpr_agrees name span ~(earlier : constexpr) ~(later : constexpr) =
  match (earlier, later) with
  | Constexpr, Not_constexpr | Not_constexpr, Constexpr ->
      [ constexpr_differs name span ~later ]
  | Constexpr, Constexpr | Not_constexpr, Not_constexpr -> []

(* A later declaration can leave the attribute out, and the first one counts. *)
let noreturn_agrees name span ~(earlier : returns) ~(later : returns) ~first =
  match (earlier, later) with
  | Returns, Never_returns ->
      [ new_attribute name span ~attribute:"noreturn" ~first ]
  | Returns, Returns | Never_returns, (Returns | Never_returns) -> []

let nodiscard_agrees name span ~earlier ~later ~first =
  match (earlier, later) with
  | None, Some (_ : Attributes.mark) ->
      [ new_attribute name span ~attribute:"nodiscard" ~first ]
  | None, None | Some _, (Some _ | None) -> []

type name_difference = {
  position : int;
  earlier : string option;
  later : string option;
}

let param_agrees name ~(earlier : string option) ~(later : string option)
    ~first_at ~at =
  if Option.equal String.equal earlier later then []
  else [ name_differs name at ~earlier ~first_at ]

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
  @ noreturn_agrees name span ~earlier:earlier.returns ~later:later.returns
      ~first
  @ nodiscard_agrees name span ~earlier:earlier.nodiscard ~later:later.nodiscard
      ~first
  @ params

let first_name_difference ~(earlier : function_) ~(later : function_) =
  match (earlier.params, later.params) with
  | Declared_in_clam earlier, Declared_in_clam later
    when List.compare_lengths earlier later = 0 ->
      List.combine earlier later
      |> List.find_mapi (fun index (earlier, later) ->
          if Option.equal String.equal earlier later then None
          else Some { position = index + 1; earlier; later })
  | Declared_in_clam _, Declared_in_clam _ | Declared_in_c, _ | _, Declared_in_c
    ->
      None
