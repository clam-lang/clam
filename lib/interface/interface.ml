include Interface_intf.Types
open Ast
module Type_syntax = Type_syntax
module Annotation = Annotation
module Diagnostic = Source.Diagnostic

type state = {
  module_ : Modules.t;
  values : t;
  diagnostics : Diagnostic.t list;  (** the last one first *)
}

let empty = Symbol.Map.empty
let union a b = Symbol.Map.union (fun _ value _ -> Some value) a b

let pp_kind ppf = function
  | Function signature -> Ty.pp_signature ppf signature
  | Variable ty -> Ty.pp ppf ty

let type_differs name span ~earlier =
  Diagnostic.error span
    ~label:(Format.asprintf "declared as `%a` before" pp_kind earlier)
    (Format.asprintf "every declaration of `%s` must give it the same type" name)

let report diagnostics st =
  { st with diagnostics = List.rev_append diagnostics st.diagnostics }

(* What stands for two declarations that differ, so that neither the body of the
   function nor its uses are reported for the difference again. *)
let reconcile earlier later =
  match (earlier, later) with
  | Function a, Function b when List.compare_lengths a.params b.params = 0 ->
      let params = List.map2 Ty.reconcile a.params b.params in
      Function { params; result = Ty.reconcile a.result b.result }
  | Variable a, Variable b -> Variable (Ty.reconcile a b)
  | (Function _ | Variable _), _ -> earlier

(* A function and a variable of one name have been reported by [Modules]. *)
let agree a b =
  match (a, b) with
  | Function a, Function b -> Ty.signatures_agree a b
  | Variable a, Variable b -> Ty.agrees a b
  | Function _, Variable _ | Variable _, Function _ -> true

let add_symbol symbol span value st =
  match Symbol.Map.find_opt symbol st.values with
  | Some earlier when agree earlier.kind value.kind -> st
  | Some earlier ->
      let kind = reconcile earlier.kind value.kind in
      { st with values = Symbol.Map.add symbol { earlier with kind } st.values }
      |> report [ type_differs (Symbol.name symbol) span ~earlier:earlier.kind ]
  | None -> { st with values = Symbol.Map.add symbol value st.values }

let add (token : Token.t option) value st =
  match token with
  | None -> st
  | Some token -> (
      match
        Option.bind (Token.name token) (fun name ->
            Modules.find name st.module_)
      with
      | Some (Known entity) -> add_symbol entity.symbol token.span value st
      | Some Unknown | None -> st)

let linkage specifiers =
  let is_extern (token : Token.t) =
    match token.kind with Extern -> true | _ -> false
  in
  if List.exists is_extern specifiers then C_symbol else Native

let missing = (Ty.Error, [])

let signature decl =
  let result, result_diagnostics =
    Option.fold ~none:missing ~some:Type_syntax.result (Fn_decl.result decl)
  in
  let params, param_diagnostics =
    Fn_decl.params decl
    |> List.map (fun p ->
        Option.fold ~none:missing ~some:Type_syntax.value (Param.ty p))
    |> List.split
  in
  ({ Ty.params; result }, result_diagnostics @ List.concat param_diagnostics)

let param_attributes p = Annotation.attributes (Param.attributes p)

let function_ decl st =
  let signature, diagnostics = signature decl in
  let linkage = linkage (Fn_decl.specifiers decl) in
  st
  |> report (Annotation.attributes (Fn_decl.attributes decl))
  |> report (Annotation.alignas (Fn_decl.alignas decl))
  |> report (List.concat_map param_attributes (Fn_decl.params decl))
  |> report diagnostics
  |> add (Fn_decl.name decl) { kind = Function signature; linkage }

let variables decl st =
  let ty, diagnostics =
    Option.fold ~none:missing ~some:Type_syntax.value (Var_decl.ty decl)
  in
  let linkage = linkage (Var_decl.specifiers decl) in
  Var_decl.variables decl
  |> List.fold
       ~init:
         (st
         |> report (Annotation.attributes (Var_decl.attributes decl))
         |> report (Annotation.alignas (Var_decl.alignas decl))
         |> report diagnostics)
       (fun st v -> add (Variable.name v) { kind = Variable ty; linkage } st)

(* [Modules] has reported the declarations it does not handle. *)
let declaration st = function
  | Decl_fn decl when List.is_empty (Fn_decl.type_params decl) ->
      function_ decl st
  | Decl_var decl -> variables decl st
  | Decl_attr decl ->
      report (Annotation.attributes (Attr_decl.attributes decl)) st
  | Decl_fn _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_module _ | Decl_module_type _ | Decl_error _ ->
      st

let read module_ ~declared file =
  let st =
    File.decls file
    |> List.fold
         ~init:{ module_; values = declared; diagnostics = [] }
         declaration
  in
  (st.values, List.rev st.diagnostics)
