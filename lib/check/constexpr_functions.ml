(* [Ast] has a [Path] of its own. *)
module File_path = Path
open Ast
open State

type calls =
  | Run of { steps : int; depth : int; file : File_path.t; text : string }
  | Skip

(* How far a `constexpr` function of the module has got. It is checked once,
   where it is written or where a constant calls it first, whichever comes
   first, and lowered once, when a constant calls it. *)
type progress =
  | Being_checked
  | Checked of { fn : Typed.fn option; run : runnable }

and runnable =
  | Has_errors
  | Not_lowered of Typed.fn
  | Lowered of Core_eval.function_

type definition = { names : Modules.t; owner : Symbol.Owner.t; decl : fn_decl }

type t = {
  calls : calls;
  module_id : Symbol.Module_id.t;
  lines : Source.Lines.t Lazy.t;
  symbols : Symbol.Supply.t;
      (** for [Lower], which makes none for a function *)
  definitions : definition Symbols.t;
  mutable progress : progress Symbols.t;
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

let set_progress ctx symbol progress =
  ctx.progress <- Symbols.add symbol progress ctx.progress

(* A `constexpr` function is checked aside from what is being checked, which
   can be another function, as for `case twice(2):` in it. One with an error
   cannot be lowered, nor one with a part that was reported before, as a syntax
   error, which is not in what its check reports. *)
let check ctx (st : State.t) symbol { names; owner; decl } =
  match Symbols.find_opt symbol ctx.progress with
  | Some (Checked { fn; _ }) -> fn
  | Some Being_checked -> failwith "a function checked within its own check"
  | None ->
      set_progress ctx symbol Being_checked;
      let fn, diagnostics =
        Diagnostics.collecting st.diagnostics @@ fun () ->
        owned_by st owner @@ fun () ->
        Flow.aside st.flow @@ fun () -> Function.check st names decl
      in
      let body =
        Option.map (Constexpr_body.check ~value:st.declarations.value) fn
      in
      let diagnostics =
        diagnostics
        @ Option.fold ~none:[]
            ~some:(fun ({ errors; _ } : Constexpr_body.t) -> errors)
            body
      in
      report_all st diagnostics;
      let run =
        match (fn, body) with
        | Some fn, Some { body = Complete; _ }
          when not (List.exists Diagnostic.is_error diagnostics) ->
            Not_lowered fn
        | Some _, Some { body = Complete | Has_reported_part; _ }
        | Some _, None
        | None, _ ->
            Has_errors
      in
      set_progress ctx symbol (Checked { fn; run });
      fn

let lowered ctx (st : State.t) ~file fn : Core_eval.function_ =
  let { Lower.fn; bodies = adts; declared_const } =
    Lower.function_alone ~symbols:ctx.symbols ~value:st.declarations.value
      ~structs:(structs st) ~file ~lines:(Lazy.force ctx.lines) fn
  in
  { fn; adts; declared_const }

(* The function [symbol] of the module, ready to run for the call at [call]. *)
let rec runnable ctx st ~file symbol ~call =
  let failed failure = Error (Constant.Call_failed { call; failure }) in
  match
    ( Symbols.find_opt symbol ctx.progress,
      Symbols.find_opt symbol ctx.definitions )
  with
  | _ when not (Symbol.Module_id.equal (Symbol.module_id symbol) ctx.module_id)
    ->
      failed Of_another_module
  | Some Being_checked, _ -> failed (Being_checked symbol)
  | Some (Checked { run = Has_errors; _ }), _ -> Error Constant.Already_reported
  | Some (Checked { run = Lowered f; _ }), _ -> Ok f
  | Some (Checked { fn; run = Not_lowered typed }), _ ->
      let f = lowered ctx st ~file typed in
      set_progress ctx symbol (Checked { fn; run = Lowered f });
      Ok f
  | None, Some definition ->
      ignore (check ctx st symbol definition);
      runnable ctx st ~file symbol ~call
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
let callee ctx (st : State.t) ~file ~call (global : Core.global) =
  let not_constexpr =
    Error
      (Constant.Call_failed
         { call; failure = Not_constexpr (name_of_global global) })
  in
  match global with
  | Native symbol -> (
      match st.declarations.value symbol with
      | Some { kind = Function { constexpr = Constexpr; _ }; _ } ->
          runnable ctx st ~file symbol ~call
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

let run_call ctx st ~steps ~depth ~file symbol args ~(at : Typed.expr) =
  let failed failure =
    Error (Constant.Call_failed { call = at.span; failure })
  in
  match (arguments st args, runnable ctx st ~file symbol ~call:at.span) with
  | Error failure, _ -> failed failure
  | _, Error error -> Error error
  | Ok args, Ok f -> (
      let find = callee ctx st ~file ~call:at.span in
      match Core_eval.call ~steps ~depth ~find f args with
      | Ok value -> (
          match Evaluated.result (structs st) at.ty value with
          | Ok value -> Ok value
          | Error failure -> failed failure)
      | Error (Failed { problem; at = where }) ->
          failed (Stopped_at { problem; at = where })
      | Error Too_many_steps -> failed (Too_many_steps steps)
      | Error Too_deep -> failed (Too_deep depth)
      | Error (Stack_full { nested }) -> failed (Stack_full nested)
      | Error (Stopped error) -> Error error)

(* A call of [symbol] where a constant is needed, as [Constant.call]. *)
let call ctx (st : State.t) symbol args ~(at : Typed.expr) =
  match st.declarations.value symbol with
  | Some { kind = Function { constexpr = Not_constexpr; _ }; _ } ->
      Error
        (Constant.Call_failed
           { call = at.span; failure = Not_constexpr (Symbol.name symbol) })
  | Some { kind = Function { constexpr = Constexpr; _ }; _ } -> (
      match ctx.calls with
      | Skip -> Error Already_reported
      | Run { steps; depth; file; _ } ->
          run_call ctx st ~steps ~depth ~file symbol args ~at)
  | Some { kind = Variable _ | Constant _ | Expression _; _ } | None ->
      Error Not_constant

let create calls module_ ~resolved bodies =
  {
    calls;
    module_id = Modules.id module_;
    lines =
      lazy
        (match calls with
        | Run { text; _ } -> Source.Lines.of_text text
        | Skip -> failwith "the lines of a module whose calls do not run");
    symbols =
      Symbol.Supply.create (Modules.id module_)
        ~next_index:(Resolve.next_index resolved);
    definitions = definitions_in bodies;
    progress = Symbols.empty;
  }

let function_ ctx st names decl =
  match
    defined_symbol names decl
    |> Option.and_then (fun symbol ->
        Symbols.find_opt symbol ctx.definitions
        |> Option.map (fun definition -> (symbol, definition)))
  with
  | Some (symbol, definition) -> check ctx st symbol definition
  | None -> Function.check st names decl
