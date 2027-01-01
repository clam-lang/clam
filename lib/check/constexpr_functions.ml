(* [Ast] has a [Path] of its own. *)
module File_path = Path
open Ast
open State

type calls = Run of { steps : int; depth : int } | Skip
type source = { path : File_path.t; text : string }

(* A function that was checked. One without an error can run. *)
type function_ = Has_errors of Typed.fn option | Can_run of Typed.fn

(* How far a `constexpr` function of the module has got. It is checked once, when
   a constant calls it or after all of them. *)
type progress = Being_checked | Checked of function_
type definition = { names : Modules.t; owner : Symbol.Owner.t; decl : fn_decl }

(* What is the same for all the functions of the module. *)
type file = {
  calls : calls;
  module_id : Symbol.Module_id.t;
  next_index : int;  (** for a symbol, of which [Lower] makes none here *)
}

type t = {
  file : file;
  path : File_path.t;
  lines : Source.Lines.t Lazy.t;
  definitions : definition Symbols.t;
  mutable progress : progress Symbols.t;
  mutable lowered : Core_eval.function_ Symbols.t;
      (** each that a constant has called *)
  bodies : Core_eval.bodies;  (** of the structs that the functions use *)
}

type checked = {
  in_file : file;
  functions : function_ Symbols.t;
  kept : State.kept;
}

let defined_symbol names decl =
  match Option.bind (Fn_decl.name decl) Token.name with
  | None -> None
  | Some name -> (
      match Modules.find name names with
      | Some (Known { symbol; _ }) -> Some symbol
      | Some (Unknown | Unusable _) | None -> None)

(* The `constexpr` functions that [bodies] define. *)
let definitions_in bodies =
  bodies
  |> List.concat_map (fun ({ names; owner; decls } : Modules.body) ->
      decls
      |> List.filter_map (function
        | Decl_fn decl
          when Fn_decl.is_constexpr decl && Option.is_some (Fn_decl.body decl)
          ->
            defined_symbol names decl
            |> Option.map (fun symbol -> (symbol, { names; owner; decl }))
        | Decl_fn _ | Decl_type _ | Decl_var _ | Decl_static_assert _
        | Decl_macro _ | Decl_attr _ | Decl_module _ | Decl_module_type _
        | Decl_using _ | Decl_error _ ->
            None))
  |> Symbols.of_list

let checked_fn = function Has_errors fn -> fn | Can_run fn -> Some fn

let set_progress ctx symbol progress =
  ctx.progress <- Symbols.add symbol progress ctx.progress

(* What a name in the body of [fn] is declared as. What is wrong with one was
   reported at the name when [fn] was checked. *)
let value_for (st : State.t) ({ span; _ } : Typed.fn) symbol =
  st.declarations.value symbol ~used_at:span

(* A `constexpr` function is checked aside from what is being checked, which
   can be another function, as for `case twice(2):` in it. One with an error
   cannot be lowered, nor one with a part that was reported before, as a syntax
   error, which is not in what its check reports. *)
let check ctx (st : State.t) symbol { names; owner; decl } =
  match Symbols.find_opt symbol ctx.progress with
  | Some (Checked function_) -> checked_fn function_
  | Some Being_checked -> failwith "a function checked within its own check"
  | None ->
      set_progress ctx symbol Being_checked;
      let fn, diagnostics =
        Diagnostics.collecting st.diagnostics @@ fun () ->
        State.aside st owner @@ fun () -> Function.check st names decl
      in
      let body =
        Option.map
          (fun (fn : Typed.fn) ->
            Constexpr_body.check ~value:(value_for st fn)
              ~has_reported_part:
                (Interface.Elaborate.has_reported_part (bodies st))
              fn)
          fn
      in
      let diagnostics =
        diagnostics
        @ Option.fold ~none:[]
            ~some:(fun ({ errors; _ } : Constexpr_body.t) -> errors)
            body
      in
      report_all st diagnostics;
      let function_ =
        match (fn, body) with
        | Some fn, Some { body = Complete; _ }
          when not (List.exists Diagnostic.is_error diagnostics) ->
            Can_run fn
        | Some _, Some { body = Complete | Has_reported_part; _ }
        | Some _, None
        | None, _ ->
            Has_errors fn
      in
      set_progress ctx symbol (Checked function_);
      fn

let lowered ctx (st : State.t) fn : Core_eval.function_ =
  let { module_id; next_index; calls = _ } = ctx.file in
  let { Lower.fn; declared_const } =
    Lower.function_alone
      ~symbols:(Symbol.Supply.create module_id ~next_index)
      ~value:(value_for st fn) ~structs:(structs st)
      ~is_assignable:(is_assignable st) ~file:ctx.path
      ~lines:(Lazy.force ctx.lines) fn
  in
  { fn; declared_const }

let lowered_once ctx st symbol fn =
  match Symbols.find_opt symbol ctx.lowered with
  | Some lowered -> lowered
  | None ->
      let lowered = lowered ctx st fn in
      ctx.lowered <- Symbols.add symbol lowered ctx.lowered;
      lowered

(* The function [symbol] of the module, ready to run for the call at [call]. *)
let rec runnable ctx st symbol ~call =
  let failed failure = Error (Constant.Call_failed { call; failure }) in
  match
    ( Symbols.find_opt symbol ctx.progress,
      Symbols.find_opt symbol ctx.definitions )
  with
  | _
    when not
           (Symbol.Module_id.equal (Symbol.module_id symbol) ctx.file.module_id)
    ->
      failed Of_another_module
  | Some Being_checked, _ -> failed (Being_checked symbol)
  | Some (Checked (Has_errors _)), _ -> Error Constant.Already_reported
  | Some (Checked (Can_run fn)), _ -> Ok (lowered_once ctx st symbol fn)
  | None, Some definition ->
      ignore (check ctx st symbol definition);
      runnable ctx st symbol ~call
  (* [Modules] rejects a `constexpr` function without a body. *)
  | None, None -> Error Already_reported

let name_of_global : Core.global -> string = function
  | Native symbol -> Symbol.name symbol
  | C_symbol name
  | Header_function name
  | Header_variable { name; _ }
  | Header_macro name ->
      name

(* What a call in a body that runs at compile time calls. A call through a
   pointer can lead to a function that is not `constexpr`. *)
let callee ctx (st : State.t) ~call (global : Core.global) =
  let not_constexpr =
    Error
      (Constant.Call_failed
         { call; failure = Not_constexpr (name_of_global global) })
  in
  match global with
  | Native symbol -> (
      match st.declarations.value symbol ~used_at:call with
      | Some { kind = Function { constexpr = Constexpr; _ }; _ } ->
          runnable ctx st symbol ~call
      | Some
          {
            kind =
              ( Function { constexpr = Not_constexpr; _ }
              | Variable _ | Constant _ | Expression _ );
            _;
          }
      | None ->
          not_constexpr)
  | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ ->
      not_constexpr

let arguments st args =
  List.fold_right
    (fun ((ty : Ty.t), value) rest ->
      Result.bind rest (fun rest ->
          Evaluated.argument (structs st) ty value
          |> Result.map (fun value -> value :: rest)))
    args (Ok [])

let run_call ctx st ~steps ~depth symbol args ~(at : Typed.expr) =
  let failed failure =
    Error (Constant.Call_failed { call = at.span; failure })
  in
  let ready =
    Result.bind (runnable ctx st symbol ~call:at.span) (fun f ->
        match arguments st args with
        | Ok args -> Ok (f, args)
        | Error failure -> failed failure)
  in
  match ready with
  | Error error -> Error error
  | Ok (f, args) -> (
      let find = callee ctx st ~call:at.span in
      match Core_eval.call ~steps ~depth ~bodies:ctx.bodies ~find f args with
      | Ok value -> (
          match Evaluated.result (structs st) at.ty value with
          | Ok value -> Ok value
          | Error failure -> failed failure)
      | Error (Failed { problem; places }) -> (
          match List.rev places with
          | { at = where; function_ = _ } :: _ ->
              failed (Stopped_at { problem; at = where })
          | [] -> failwith "a failure in no function")
      | Error Too_many_steps -> failed (Too_many_steps steps)
      | Error Too_deep -> failed (Too_deep depth)
      | Error (Stack_full { nested }) -> failed (Stack_full nested)
      | Error (Stopped error) -> Error error)

(* A call of [symbol] where a constant is needed, as [Constant.call]. *)
let call ctx (st : State.t) symbol args ~(at : Typed.expr) =
  match st.declarations.value symbol ~used_at:at.span with
  | Some { kind = Function { constexpr = Not_constexpr; _ }; _ } ->
      Error
        (Constant.Call_failed
           { call = at.span; failure = Not_constexpr (Symbol.name symbol) })
  | Some { kind = Function { constexpr = Constexpr; _ }; _ } -> (
      match ctx.file.calls with
      | Skip -> Error Already_reported
      | Run { steps; depth } -> run_call ctx st ~steps ~depth symbol args ~at)
  | Some { kind = Variable _ | Constant _ | Expression _; _ } | None ->
      Error Not_constant

(* The body of each struct is converted once for the file. One that is still being
   read is only behind pointers in a function that runs, so nothing asks for
   it. *)
let bodies_in_core bodies =
  Core_eval.bodies (fun id ->
      match Interface.Elaborate.known_body bodies id with
      | Some body -> Lower.body_alone body
      | None -> failwith "a value of a struct that is only declared")

let with_source { path; text } file ~bodies ~definitions ~progress =
  {
    file;
    path;
    lines = lazy (Source.Lines.of_text text);
    definitions;
    progress;
    lowered = Symbols.empty;
    bodies = bodies_in_core bodies;
  }

let create calls source module_ ~resolved ~bodies written =
  with_source source
    {
      calls;
      module_id = Modules.id module_;
      next_index = Resolve.next_index resolved;
    }
    ~bodies ~definitions:(definitions_in written) ~progress:Symbols.empty

let check_all ctx st =
  Symbols.iter
    (fun symbol definition -> ignore (check ctx st symbol definition))
    ctx.definitions;
  let functions =
    Symbols.map
      (function
        | Checked function_ -> function_
        | Being_checked -> failwith "a function whose check has not ended")
      ctx.progress
  in
  { in_file = ctx.file; functions; kept = State.kept st }

let after { in_file; functions; kept = _ } source ~bodies =
  with_source source in_file ~bodies ~definitions:Symbols.empty
    ~progress:(Symbols.map (fun function_ -> Checked function_) functions)

let kept { kept; _ } = kept

let function_ ctx st names decl =
  match
    defined_symbol names decl
    |> Option.and_then (fun symbol -> Symbols.find_opt symbol ctx.progress)
  with
  | Some (Checked function_) -> checked_fn function_
  | Some Being_checked | None -> Function.check st names decl
