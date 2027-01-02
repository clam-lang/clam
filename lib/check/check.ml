(* [Ast] has a [Path] of its own. *)
module File_path = Path
open Ast
open State

type unknown_member = State.unknown_member = {
  name : Source.Span.t;
  base : Ty.t;
}

type calls = Constexpr_functions.calls =
  | Run of { steps : int; depth : int }
  | Skip

type source = Constexpr_functions.source = { path : File_path.t; text : string }
type constexpr_functions = Constexpr_functions.checked
type lowered_functions = Lowered_functions.t
type of_modules = Constexpr_functions.of_modules

let names functions = (Constexpr_functions.kept functions).names
let locals functions = (Constexpr_functions.kept functions).locals

let constants functions =
  State.values (Constexpr_functions.kept functions).constants

let unknown_members functions =
  (Constexpr_functions.kept functions).unknown_members

let slice_member_names = Expression.slice_member_names
let functions_without_errors = Constexpr_functions.without_errors
let for_others = Constexpr_functions.for_others

let constant st span value =
  match Constant.required_of_variable ~call:st.call value with
  | Ok constant -> Some constant
  | Error error ->
      Errors.initializer_not_constant span error |> Option.iter (report st);
      None

let variable st module_ v : Typed.variable option =
  let name = Variable.name v in
  match (name, State.top_level st module_ name, Variable.initializer_ v) with
  | _, Some (_, Variable _), None ->
      report_at st (span v) Errors.no_initializer;
      None
  | Some { span; _ }, Some (symbol, Variable { ty; _ }), Some e ->
      Expression.expr st ~expected:(Ty.drop_outer_restrict ty) e
      |> constant st (expr_span e)
      |> Option.map (fun value -> { Typed.symbol; value; span })
  | _, Some (_, (Function _ | Constant _ | Expression _)), _
  | None, _, _
  | _, None, _ ->
      None

let variables st module_ decl =
  if Var_decl.is_extern decl then []
  else List.filter_map (variable st module_) (Var_decl.variables decl)

let constexpr target ~loaded module_ ~resolved ~calls ~of_modules source file
    ({ declarations; bodies } : Interface.on_demand) :
    Constexpr_functions.checked Interface.checks =
  let functions =
    Modules.bodies_of_file (File.decls file) module_
    |> Constexpr_functions.create calls source module_ ~resolved ~of_modules
         ~bodies
  in
  let st =
    create target (Modules.id module_) ~loaded ~resolved ~declarations ~bodies
      ~constant:Constant_expression.in_type
      ~call:(Constexpr_functions.call functions)
      ~addressed:(lazy (Uses.addressed resolved (syntax file)))
      ~kept:nothing_kept
  in
  let around : Constant_expression.around =
    {
      loaded;
      origin = Resolve.origin resolved;
      call = st.call;
      bodies;
      aligned_typedef = declarations.aligned_typedef;
    }
  in
  {
    constant = Constant_expression.at_module_level target around;
    eval_const = Constant_expression.initializer_ target around;
    functions =
      (fun () ->
        let checked = Constexpr_functions.check_all functions st in
        (checked, (finish st).diagnostics));
  }

(* {1 Definitions} *)

(* The variables and the functions that [body] declares. *)
let definitions_in constexpr st ({ names; owner; decls } : Modules.body) =
  owned_by st owner @@ fun () ->
  let variables =
    decls
    |> List.concat_map (function
      | Decl_var decl -> variables st names decl
      | _ -> [])
  in
  let functions =
    decls
    |> List.filter_map (function
      | Decl_fn decl -> Constexpr_functions.function_ constexpr st names decl
      | _ -> None)
  in
  functions
  |> List.filter (fun ({ symbol; _ } : Typed.fn) ->
      not (Constexpr_functions.is_of_file constexpr symbol))
  |> List.concat_map Failures.in_function
  |> List.iter (fun ({ at; undefined } : Failures.t) ->
      report st (Errors.always_fails at undefined));
  (variables, functions)

let definitions constexpr st bodies =
  let variables, functions =
    List.map (definitions_in constexpr st) bodies |> List.split
  in
  (List.concat variables, List.concat functions)

(* The body of a functor is checked where it is written, as a file of its own. *)
let functors constexpr st module_ decls =
  Modules.written_functors decls module_
  |> List.filter_map (fun ({ functor_id; _ } as functor_ : Modules.functor_) ->
      match Modules.bodies_of_functor functor_ module_ with
      | [] -> None
      | bodies ->
          let variables, functions = definitions constexpr st bodies in
          Some ({ functor_id; functions; variables } : Typed.functor_))

type checked_module = {
  typed : Typed.t;
  constants : Interface.constant Symbol.Map.t;
  unknown_members : unknown_member list;
  diagnostics : Diagnostic.t list;
}

(* [definitions] is for what is outside of the functors. *)
let check_with ~definitions target ~loaded module_ ~resolved
    ~(interface : Interface.t) ~real ~(constexpr : Constexpr_functions.checked)
    ~of_modules source file =
  let decls = File.decls file in
  let bodies = Modules.bodies_of_file decls module_ in
  let kept = Constexpr_functions.kept constexpr in
  let known =
    Interface.Elaborate.bodies ~structs:interface.structs ~enums:interface.enums
  in
  let constexpr =
    Constexpr_functions.after constexpr source ~of_modules ~bodies:known
  in
  let st =
    create target (Modules.id module_) ~loaded ~resolved
      ~declarations:(Interface.declarations ~real interface)
      ~bodies:known ~constant:Constant_expression.in_type
      ~call:(Constexpr_functions.call constexpr)
      ~addressed:(lazy (Uses.addressed resolved (syntax file)))
      ~kept
  in
  let variables, functions = definitions constexpr st bodies in
  let functors = functors constexpr st module_ decls in
  let { structs; diagnostics; locals; constants; names; unknown_members } =
    finish st
  in
  let typed : Typed.t =
    {
      module_id = Modules.id module_;
      next_index = Resolve.next_index resolved;
      functions;
      variables;
      functors;
      structs;
      locals;
      names;
    }
  in
  { typed; constants; unknown_members; diagnostics }

let run = check_with ~definitions
let functors_of = check_with ~definitions:(fun _ _ _ -> ([], []))
