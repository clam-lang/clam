(* [Ast] has a [Path] of its own. *)
module File_path = Path
open Ast
open State

type calls = Run of { steps : int; depth : int } | Skip
type source = { path : File_path.t; text : string }
type of_modules = Symbol.Module_id.t -> Lowered_functions.t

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
  of_modules : of_modules;
}

type checked = {
  in_file : file;
  functions : function_ Symbols.t;
  kept : State.kept;
}

(* Raised in an evaluation that needs a type of this file which has no value: one
   that needs itself, with what to report, or one with a part that was reported
   before. *)
exception Needs_itself of (Source.Span.t -> Diagnostic.t)
exception Part_reported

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

(* This is a part of the check of the function, as nobody compiles the `.clmi` that
   it can be in by itself. *)
let always_fails fn =
  Failures.in_function fn
  |> List.map (fun ({ at; undefined } : Failures.t) ->
      Errors.always_fails at undefined)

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
        @ Option.fold ~none:[] ~some:always_fails fn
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

(* The functions that an interface defines are of its module, but not of the
   `.clm`, which takes them as it does those of another module. *)
let is_of_file ctx symbol =
  Symbols.mem symbol ctx.progress || Symbols.mem symbol ctx.definitions

let lowered_once ctx st symbol fn =
  match Symbols.find_opt symbol ctx.lowered with
  | Some lowered -> lowered
  | None ->
      let lowered = lowered ctx st fn in
      ctx.lowered <- Symbols.add symbol lowered ctx.lowered;
      lowered

(* The function [symbol] of the file, ready to run for the call at [call]. *)
let rec runnable_of_file ctx st symbol ~call =
  match
    ( Symbols.find_opt symbol ctx.progress,
      Symbols.find_opt symbol ctx.definitions )
  with
  | Some Being_checked, _ ->
      Error (Constant.Call_failed { call; failure = Being_checked symbol })
  | Some (Checked (Has_errors _)), _ -> Error Constant.Already_reported
  | Some (Checked (Can_run fn)), _ -> Ok (lowered_once ctx st symbol fn)
  | None, Some definition ->
      ignore (check ctx st symbol definition);
      runnable_of_file ctx st symbol ~call
  | None, None -> failwith "a `constexpr` function of another file"

(* [f] of another file, as this one sees its types. That file knows only the
   `.clmi` of this one:

     main.clmi    type Key;
     table.clm    constexpr bool is_none(main::Key*? key) { ... }
     main.clm     type Key = int;

   Here, `is_none` takes an `int*?`. *)
let as_seen_here (st : State.t) ({ fn; declared_const } : Core_eval.function_)
    ~call : Core_eval.function_ =
  match st.declarations.real with
  | None -> { fn; declared_const }
  | Some real ->
      let real = real ~used_at:call in
      let abstract symbol =
        match real.abstract symbol with
        | { ty = Error; _ } -> raise Part_reported
        | slot -> slot
      in
      { fn = Lower.with_types { real with abstract } fn; declared_const }

(* A function of another file was checked there. If that had an error, the calls of
   this file would be [Skip]. *)
let of_another_file ctx st symbol ~call =
  match Symbols.find_opt symbol ctx.lowered with
  | Some lowered -> lowered
  | None ->
      let functions = ctx.of_modules (Symbol.module_id symbol) in
      let seen =
        as_seen_here st (Lowered_functions.find functions symbol) ~call
      in
      ctx.lowered <- Symbols.add symbol seen ctx.lowered;
      seen

let runnable ctx st symbol ~call =
  if is_of_file ctx symbol then runnable_of_file ctx st symbol ~call
  else Ok (of_another_file ctx st symbol ~call)

let name_of_global : Core.global -> string = function
  | Native symbol -> Symbol.name symbol
  | C_symbol { name; _ }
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

(* What is wrong with the evaluation that stopped in the last of [places]. An
   error is about one file, so it is at the last place that is in this one: the
   call at [call], or a statement in a function of the module that it led to. *)
let stopped ctx problem places ~call : Constant.call_failure =
  let rec last_here at ~inside : Core_eval.place list -> _ = function
    | [] -> (at, inside)
    | { function_; at } :: rest when is_of_file ctx function_ ->
        last_here at ~inside:rest rest
    | _ :: rest -> last_here at ~inside rest
  in
  match last_here call ~inside:places places with
  | at, [] -> Stopped_at { problem; at }
  | at, called :: inside ->
      let { function_; at = stopped_at } : Core_eval.place =
        List.fold ~init:called (fun _ innermost -> innermost) inside
      in
      let module_id = Symbol.module_id function_ in
      let functions = ctx.of_modules module_id in
      Stopped_in_another_file
        {
          problem;
          at;
          called = Symbol.name called.function_;
          inside =
            {
              function_ = Symbol.name function_;
              file =
                Symbol.Module_id.path_from module_id
                  ~includer:ctx.file.module_id
                |> File_path.with_extension
                     (Lowered_functions.extension functions);
              position = Lowered_functions.position functions stopped_at;
            };
        }

let evaluate ctx st ~floating ~steps ~depth symbol args ~(at : Typed.expr) =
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
      match
        Core_eval.call ~floating ~steps ~depth ~bodies:ctx.bodies ~find f args
      with
      | Ok value -> (
          match Evaluated.result (structs st) at.ty value with
          | Ok value -> Ok value
          | Error failure -> failed failure)
      | Error (Failed { problem; places }) ->
          failed (stopped ctx problem places ~call:at.span)
      | Error Too_many_steps -> failed (Too_many_steps steps)
      | Error Too_deep -> failed (Too_deep depth)
      | Error (Stack_full { nested }) -> failed (Stack_full nested)
      | Error (Stopped error) -> Error error)

let run_call ctx st ~floating ~steps ~depth symbol args ~(at : Typed.expr) =
  match evaluate ctx st ~floating ~steps ~depth symbol args ~at with
  | result -> result
  | exception Needs_itself diagnostic ->
      report st (diagnostic at.span);
      Error Already_reported
  | exception Part_reported -> Error Already_reported

(* A call of [symbol] where a constant is needed, as [Constant.call]. *)
let call ctx (st : State.t) ~floating symbol args ~(at : Typed.expr) =
  match st.declarations.value symbol ~used_at:at.span with
  | Some { kind = Function { constexpr = Not_constexpr; _ }; _ } ->
      Error
        (Constant.Call_failed
           { call = at.span; failure = Not_constexpr (Symbol.name symbol) })
  | Some { kind = Function { constexpr = Constexpr; _ }; _ } -> (
      match ctx.file.calls with
      | Skip -> Error Already_reported
      | Run { steps; depth } ->
          run_call ctx st ~floating ~steps ~depth symbol args ~at)
  | Some { kind = Variable _ | Constant _ | Expression _; _ } | None ->
      Error Not_constant

(* The body of each struct is converted once for the file. The check of a function
   of this file has read the members of each value in it. One of another module
   can be the first to need those of a struct of this file's `.clmi`. *)
let bodies_in_core bodies =
  let body_of id =
    match Interface.Elaborate.read_body bodies id with
    | Error diagnostic -> raise (Needs_itself diagnostic)
    | Ok None -> failwith "a value of a struct that is only declared"
    | Ok (Some body) ->
        let is_reported ({ slot; _ } : Ty.member) =
          Interface.Elaborate.has_reported_part bodies slot.ty
        in
        if Iarray.exists is_reported (Ty.members_of body) then
          raise Part_reported;
        Lower.body_alone body
  in
  Core_eval.bodies body_of

let with_source { path; text } file ~of_modules ~bodies ~definitions ~progress =
  {
    file;
    path;
    lines = lazy (Source.Lines.of_text text);
    definitions;
    progress;
    lowered = Symbols.empty;
    bodies = bodies_in_core bodies;
    of_modules;
  }

let create calls source module_ ~resolved ~of_modules ~bodies written =
  with_source source
    {
      calls;
      module_id = Modules.id module_;
      next_index = Resolve.next_index resolved;
    }
    ~of_modules ~bodies ~definitions:(definitions_in written)
    ~progress:Symbols.empty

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

let after { in_file; functions; kept = _ } source ~of_modules ~bodies =
  with_source source in_file ~of_modules ~bodies ~definitions:Symbols.empty
    ~progress:(Symbols.map (fun function_ -> Checked function_) functions)

let for_others
    { in_file = { module_id; next_index; calls = _ }; functions; kept = _ }
    { path; text } types =
  Lowered_functions.create ~path ~text
    ~symbols:(Symbol.Supply.create module_id ~next_index)
    types
    (Symbols.filter_map
       (fun _ -> function Can_run fn -> Some fn | Has_errors _ -> None)
       functions)

let kept { kept; _ } = kept

let without_errors { functions; _ } =
  Symbols.bindings functions
  |> List.filter_map (function
    | _, Can_run fn -> Some fn
    | _, Has_errors _ -> None)

let function_ ctx st names decl =
  match
    defined_symbol names decl
    |> Option.and_then (fun symbol -> Symbols.find_opt symbol ctx.progress)
  with
  | Some (Checked function_) -> checked_fn function_
  | Some Being_checked | None -> Function.check st names decl
