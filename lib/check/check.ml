(* [Ast] has a [Path] of its own. *)
module File_path = Path
open Ast
open State

(* [Resolve] does not look up the types in a function's header. *)
let qualifiers_named (st : State.t) module_ path =
  match Modules.lookup path module_ with
  | Ok (Some { symbol; _ }) ->
      Symbols.find_opt symbol st.interface.types
      |> Option.fold ~none:Ty.unqualified ~some:(fun (slot : Ty.slot) ->
          Ty.qualifiers slot)
  | Ok None | Error _ -> Ty.unqualified

let param (st : State.t) module_ p ty : Typed.param =
  let qualifiers =
    match Param.ty p with
    | Some written when not (Ty.is_error ty) ->
        Interface.Elaborate.param_qualifiers written
          ~named:(qualifiers_named st module_)
    | Some _ | None -> Ty.unqualified
  in
  let slot = Ty.qualify qualifiers (Ty.mutable_ ty) in
  { symbol = bind st (Param.name p) slot; slot }

(* The symbol and type [Interface] gave a function at the module's top level.
   [None] when its declaration has been reported. *)
let top_level (st : State.t) module_ (token : Token.t option) =
  match Option.bind token Token.name with
  | None -> None
  | Some name -> (
      match Modules.find name module_ with
      | Some (Known { symbol; _ }) ->
          Symbols.find_opt symbol st.interface.values
          |> Option.map (fun (value : Interface.value) -> (symbol, value.kind))
      | Some (Unknown | Not_implemented _) | None -> None)

(* For a body whose end can be reached. *)
let check_end st ~(result : Ty.t) body =
  match result with
  | Void | Error -> ()
  | Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Slice _ ->
      report_at st (closing_brace body) (fun span ->
          Errors.end_without_return span result)

let body (st : State.t) ~result block =
  Flow.start st.flow;
  let body = Statement.body st ~result block in
  if Flow.is_reachable st.flow then check_end st ~result block;
  body

(* What a body takes and returns must have a size. *)
let sized st node ty =
  match State.incomplete st ty with
  | Some diagnostic ->
      report_at st (Option.bind node span) diagnostic;
      Ty.Error
  | None -> ty

let function_ st module_ decl : Typed.fn option =
  let name = Fn_decl.name decl in
  match (Fn_decl.body decl, name, top_level st module_ name) with
  | ( Some block,
      Some { span; _ },
      Some (symbol, Function { signature = { params; result; _ }; _ }) )
    when List.compare_lengths params (Fn_decl.params decl) = 0 ->
      let sized_param p ty = sized st (Param.ty p) ty |> param st module_ p in
      let params = List.map2 sized_param (Fn_decl.params decl) params in
      let result = sized st (Fn_decl.result decl) result in
      let { Source.Span.stop; _ } = node_span block in
      let closing_brace = Source.Span.make (Source.Offset.add stop (-1)) stop in
      Some
        {
          symbol;
          params;
          result;
          body = body st ~result block;
          span;
          closing_brace;
        }
  | _ -> None

let constant st span value =
  match Constant.required ~call:st.call value with
  | Ok constant -> Some constant
  | Error error ->
      Errors.initializer_not_constant span error |> Option.iter (report st);
      None

let variable st module_ v : Typed.variable option =
  let name = Variable.name v in
  match (name, top_level st module_ name, Variable.initializer_ v) with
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

let not_a_constant (purpose : Interface.Elaborate.constant_purpose) =
  match purpose with
  | Length -> Errors.length_not_constant
  | Index -> Errors.index_not_constant
  | Enumerator -> Errors.enumerator_not_constant
  | Width -> Errors.width_not_constant

let integer_constant st purpose e : Integer.typed_value option =
  let value = Expression.infer st e in
  match (value.ty, Constant.eval value) with
  | Integer ty, Ok constant -> Some { ty; value = Constant.int_of constant }
  | Bool, Ok constant ->
      Some { ty = Integer.int; value = Constant.int_of constant }
  | (Integer _ | Bool), Error error ->
      not_a_constant purpose (expr_span e) error |> Option.iter (report st);
      None
  | Error, _ -> None
  | ty, _ ->
      report_expr st e (fun span -> Errors.not_an_integer span ty);
      None

(* What a constant can be of, and what it is then:

     constexpr int LIMIT = 64;            Integer_constant
     constexpr bool VERBOSE = true;       Bool_constant
     constexpr Colour FIRST = RED;        Enum_constant

   A struct, an array or a pointer needs an object in the C, which is not
   implemented. [has_constant_type] has kept to the types above, and the
   initializer has been converted to [declared], so the value is one of those
   types. A value of an enum is an [Int_value] of the enum's integer type, so
   [declared] says which of the two an [Int_value] is. *)
let constant_of_value ~(declared : Ty.t) (value : Typed.constant) :
    Interface.constant =
  match (declared, value) with
  | Enum enum, Int_value { value; _ } -> Enum_constant { enum; value }
  | _, Int_value { ty; value } -> Integer_constant { ty; value }
  | _, Floating_value { ty; value } -> Floating_constant { ty; value }
  | _, Bool_value value -> Bool_constant value
  | _, Null_value _ -> Null
  | ( _,
      ( Function_address _ | Address _ | Text_value _ | Array_value _
      | Zero_value | Slice_value _ | Struct_value _ | Union_value _
      | Case_value _ ) ) ->
      failwith "a constant of a type that a constant cannot have"

let has_constant_type : Ty.t -> bool = function
  | Integer _ | Floating _ | Bool | Enum _ | Nullptr -> true
  | Error | Void | Pointer _ | Optional _ | Function _ | Struct _ | Union _
  | Enum_union _ | Abstract _ | Array _ | Slice _ ->
      false

let constant_type_not_implemented span ty =
  Diagnostic.not_implemented span
    (Format.asprintf "a `constexpr` constant of type `%a` is" Ty.pp ty)

let type_in_constant span =
  Diagnostic.not_implemented span "a type name in the value of a constant is"

(* A type that a constant cannot have is reported before the initializer is
   checked, which could need the members of a struct. *)
let constant_value st ~(declared : Ty.slot) e =
  if Ty.is_error declared.ty then None
  else if not (has_constant_type declared.ty) then (
    report st (constant_type_not_implemented (expr_span e) declared.ty);
    None)
  else
    let typed = Expression.expr st ~expected:declared.ty e in
    match Constant.eval typed with
    | Ok value -> Some (constant_of_value ~declared:declared.ty value)
    | Error error ->
        Errors.constant_not_constant (expr_span e) error
        |> Option.iter (report st);
        None

(* What [symbol] is in a constant in a function. An enumerator whose body is
   being read is an integer, and a parameter or a local variable is no
   constant. *)
let name_in_function (st : State.t) symbol : Interface.name_in_constant =
  match
    ( Symbols.find_opt symbol st.constants,
      Symbols.find_opt symbol st.being_read,
      Symbols.find_opt symbol st.interface.values )
  with
  | Some constant, _, _ -> Has_value constant
  | None, Some value, _ -> Interface.enumerator_being_read value
  | None, None, _ when Symbols.mem symbol st.locals -> Not_constant
  | None, None, Some value -> Interface.in_constant value
  | None, None, None
    when Symbols.mem symbol st.local_types
         || Symbols.mem symbol st.interface.types ->
      Type_name
  | None, None, None -> Reported

(* A constant that is checked alone names no function, as [checked_alone] has
   rejected each one. *)
let calls_nothing _ _ ~at:_ = Error Constant.Not_constant

(* The spans of the functions that [e] calls by name, as `f` in `f(1) + 2`. *)
let called_in e =
  find_all Ast.expr (expr_syntax e)
  |> List.filter_map (function
    | Expr_call c -> Expr_call.callee c |> Option.map expr_span
    | Expr_lit _ | Expr_path _ | Expr_paren _ | Expr_prefix _ | Expr_postfix _
    | Expr_binary _ | Expr_cond _ | Expr_index _ | Expr_member _ | Expr_slice _
    | Expr_sizeof _ | Expr_alignof _ | Expr_compound _ | Expr_cast _
    | Expr_macro _ | Expr_braced _ | Expr_error _ ->
        None)

(* [e] is checked by [check] as any other expression, in a module that has only
   the constants that it names. For `Small * 4` in

     type Size = enum { Small = 1, Large = Small * 4 };

   that is one value: `Small`, an `int` of 1. That is why the types of a
   module's interface can be known before its bodies are resolved. [named] says
   what each path in [e] is, and [resolved] has its symbol. A name of a type is
   not implemented. A function that is called there is a call of a function
   that is not `constexpr`, or one that is not implemented yet. Another name of
   a function, or one of a variable, is reported by [not_constant], at the
   name. *)
let rec checked_alone :
    'a.
    Target.t ->
    Symbol.Module_id.t ->
    resolved:Resolve.t ->
    named:Interface.names_in_constant ->
    not_constant:(Source.Span.t -> Diagnostic.t option) ->
    Ast.expr ->
    (State.t -> 'a option) ->
    'a option * Diagnostic.t list =
 fun target module_id ~resolved ~named ~not_constant e check ->
  let names =
    find_all Ast.path (expr_syntax e)
    |> List.map (fun path -> (path, (named path : Interface.name_in_constant)))
  in
  let callees = called_in e in
  let is_called span = List.exists (Source.Span.equal span) callees in
  let rejected (path, (named : Interface.name_in_constant)) =
    match (named, span path) with
    | Type_name, Some span -> Some (type_in_constant span)
    | Function_name Not_constexpr, Some span when is_called span ->
        Resolve.use path resolved
        |> Option.map (fun symbol ->
            Errors.not_constexpr_call span (Symbol.name symbol))
    | Function_name Constexpr, Some span when is_called span ->
        Some (Errors.constexpr_call_not_implemented span)
    | (Not_constant | Function_name _), Some span -> not_constant span
    | (Type_name | Not_constant | Function_name _), None
    | (Has_value _ | Reported), _ ->
        None
  in
  let has_value (_, (named : Interface.name_in_constant)) =
    match named with
    | Has_value _ -> true
    | Not_constant | Function_name _ | Type_name | Reported -> false
  in
  if not (List.for_all has_value names) then
    (None, List.filter_map rejected names)
  else
    let value (path, (named : Interface.name_in_constant)) =
      match named with
      | Has_value constant ->
          Resolve.use path resolved
          |> Option.map (fun symbol ->
              (symbol, { Interface.kind = Constant constant; linkage = Native }))
      | Not_constant | Function_name _ | Type_name | Reported -> None
    in
    let values = List.filter_map value names |> Symbols.of_list in
    let st =
      create target module_id ~resolved
        ~interface:{ Interface.empty with values }
        ~constant:(constant_in_function target)
        ~call:(fun _ -> calls_nothing)
        ~addressed:Symbol.Set.empty
    in
    let found = check st in
    (found, (finish st).diagnostics)

(* A constant in a type in a function, as `int[N]`. Its names were resolved
   with the function's. *)
and constant_in_function target (outer : State.t) purpose e :
    Interface.Elaborate.evaluated =
  let named path =
    Resolve.use path outer.resolved
    |> Option.fold ~none:Interface.Reported ~some:(name_in_function outer)
  in
  let found, diagnostics =
    checked_alone target
      (Symbol.Module_id.built_in "<constant>")
      ~resolved:outer.resolved ~named
      ~not_constant:(fun span -> not_a_constant purpose span Not_constant)
      e
      (fun st -> integer_constant st purpose e)
  in
  { found; diagnostics }

(* A constant at module level, whose names are resolved in [scope] here. *)
let at_module_level target scope ~named ~not_constant e check =
  let resolved, resolve_diagnostics = Resolve.in_initializer scope e in
  let found, diagnostics =
    checked_alone target (Modules.id scope) ~resolved ~named ~not_constant e
      check
  in
  (found, resolve_diagnostics @ diagnostics)

let constant target scope ~named purpose e : Interface.Elaborate.evaluated =
  let found, diagnostics =
    at_module_level target scope ~named
      ~not_constant:(fun span -> not_a_constant purpose span Not_constant)
      e
      (fun st -> integer_constant st purpose e)
  in
  { found; diagnostics }

let eval_const target scope ~named ~declared e : Interface.evaluated_constant =
  let found, diagnostics =
    at_module_level target scope ~named
      ~not_constant:(fun span -> Errors.constant_not_constant span Not_constant)
      e
      (fun st -> constant_value st ~declared e)
  in
  { found; diagnostics }

(* {1 Calls at compile time} *)

type calls = Run of { steps : int; file : File_path.t; text : string } | Skip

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

type compile_time = {
  calls : calls;
  module_id : Symbol.Module_id.t;
  lines : Source.Lines.t Lazy.t;
  symbols : Symbol.Supply.t;
      (** for [Lower], which makes none for a function *)
  definitions : definition Symbols.t;  (** of the `constexpr` functions *)
  mutable progress : progress Symbols.t;
}

let defined_symbol names decl =
  match Option.bind (Fn_decl.name decl) Token.name with
  | None -> None
  | Some name -> (
      match Modules.find name names with
      | Some (Known { symbol; _ }) -> Some symbol
      | Some (Unknown | Not_implemented _) | None -> None)

(* The `constexpr` functions that [bodies] define. *)
let constexpr_definitions bodies =
  bodies
  |> List.concat_map (fun ({ names; owner; decls } : Modules.body) ->
      decls
      |> List.filter_map (function
        | Decl_fn decl
          when Fn_decl.is_constexpr decl && Option.is_some (Fn_decl.body decl)
          ->
            defined_symbol names decl
            |> Option.map (fun symbol -> (symbol, { names; owner; decl }))
        | _ -> None))
  |> Symbols.of_list

let set_progress ctx symbol progress =
  ctx.progress <- Symbols.add symbol progress ctx.progress

(* A `constexpr` function is checked aside from what is being checked, which
   can be another function, as for `case twice(2):` in it. What its check
   reports decides whether it can be lowered: one with an error cannot. *)
let check_constexpr ctx (st : State.t) symbol { names; owner; decl } =
  match Symbols.find_opt symbol ctx.progress with
  | Some (Checked { fn; _ }) -> fn
  | Some Being_checked -> failwith "a function checked within its own check"
  | None ->
      set_progress ctx symbol Being_checked;
      let fn, diagnostics =
        Diagnostics.collecting st.diagnostics @@ fun () ->
        owned_by st owner @@ fun () ->
        Flow.aside st.flow @@ fun () -> function_ st names decl
      in
      let diagnostics =
        diagnostics
        @ Option.fold ~none:[]
            ~some:(Constexpr_body.errors st.interface.values)
            fn
      in
      report_all st diagnostics;
      let run =
        match fn with
        | Some fn when not (List.exists Diagnostic.is_error diagnostics) ->
            Not_lowered fn
        | Some _ | None -> Has_errors
      in
      set_progress ctx symbol (Checked { fn; run });
      fn

let lowered ctx (st : State.t) ~file fn : Core_eval.function_ =
  let { Lower.fn; adts } =
    Lower.function_alone ~symbols:ctx.symbols ~interface:st.interface
      ~structs:(structs st) ~file ~lines:(Lazy.force ctx.lines) fn
  in
  { fn; adts }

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
      ignore (check_constexpr ctx st symbol definition);
      runnable ctx st ~file symbol ~call
  | None, None -> Error Already_reported

let name_of_global : Core.global -> string = function
  | Native symbol -> Symbol.name symbol
  | C_symbol name
  | Header_function { name; _ }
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
      match Symbols.find_opt symbol st.interface.values with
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

(* Whether [global] is a function that this module defines, which no other
   name can stand for. A name that a module type or a functor gives, or that
   another module or C has, may stand for any function until [Mono]. An
   argument of the call gives a function of C as a [Native] symbol too, so its
   linkage decides. *)
let identity ctx (st : State.t) (global : Core.global) : Core_eval.identity =
  match global with
  | Native symbol -> (
      let linkage = (Symbols.find symbol st.interface.values).linkage in
      match (linkage, Symbol.owner symbol) with
      | Native, In_file _
        when Symbol.Module_id.equal (Symbol.module_id symbol) ctx.module_id ->
          Defined_here
      | ( (Native | C_symbol | C_header _),
          ( In_file _ | Module _ | Module_type | Parameter _ | Functor _
          | Application _ ) ) ->
          May_be_another)
  | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ ->
      May_be_another

(* How a message names [global]: by its path in the file, and that of a
   function of another module after the name of that module, as
   `counter::get` and `shape::area`. A function of C has its name in C. *)
let path_of_global ctx (st : State.t) : Core.global -> string = function
  | Native symbol -> (
      match (Symbols.find symbol st.interface.values).linkage with
      | C_symbol | C_header _ -> Symbol.name symbol
      | Native ->
          let module_id = Symbol.module_id symbol in
          let file =
            if Symbol.Module_id.equal module_id ctx.module_id then []
            else [ Symbol.Module_id.name module_id ]
          in
          file
          @ Symbol.Owner.path (Symbol.owner symbol)
          @ [ Symbol.name symbol ]
          |> String.concat "::")
  | C_symbol name
  | Header_function { name; _ }
  | Header_variable { name; _ }
  | Header_macro name ->
      name

let arguments st args =
  List.fold_right
    (fun ((ty : Ty.t), value) rest ->
      Result.bind rest (fun rest ->
          Evaluated.argument (structs st) ty value
          |> Result.map (fun value -> value :: rest)))
    args (Ok [])

let run_call ctx st ~steps ~file symbol args ~(at : Typed.expr) =
  let failed failure =
    Error (Constant.Call_failed { call = at.span; failure })
  in
  match (arguments st args, runnable ctx st ~file symbol ~call:at.span) with
  | Error failure, _ -> failed failure
  | _, Error error -> Error error
  | Ok args, Ok f -> (
      let find = callee ctx st ~file ~call:at.span in
      match Core_eval.call ~steps ~find ~identity:(identity ctx st) f args with
      | Ok value -> (
          match Evaluated.result (structs st) at.ty value with
          | Ok value -> Ok value
          | Error failure -> failed failure)
      | Error (Failed { problem; at = where }) ->
          failed (Stopped_at { problem; at = where })
      | Error (Maybe_same_function { left; right; at = where }) ->
          failed
            (Maybe_same_function
               {
                 left = path_of_global ctx st left;
                 right = path_of_global ctx st right;
                 at = where;
               })
      | Error Too_many_steps -> failed (Too_many_steps steps)
      | Error (Stopped error) -> Error error)

(* A call of [symbol] where a constant is needed, as [Constant.call]. *)
let call_at_compile_time ctx (st : State.t) symbol args ~(at : Typed.expr) =
  match Symbols.find_opt symbol st.interface.values with
  | Some { kind = Function { constexpr = Not_constexpr; _ }; _ } ->
      Error
        (Constant.Call_failed
           { call = at.span; failure = Not_constexpr (Symbol.name symbol) })
  | Some { kind = Function { constexpr = Constexpr; _ }; _ } -> (
      match ctx.calls with
      | Skip -> Error Already_reported
      | Run { steps; file; _ } -> run_call ctx st ~steps ~file symbol args ~at)
  | Some { kind = Variable _ | Constant _ | Expression _; _ } | None ->
      Error Not_constant

(* {1 Definitions} *)

(* The variables and the functions that [body] declares. *)
let definitions_in ctx st ({ names; owner; decls } : Modules.body) =
  owned_by st owner @@ fun () ->
  let variables =
    decls
    |> List.concat_map (function
      | Decl_var decl -> variables st names decl
      | _ -> [])
  in
  let function_of decl =
    match
      Option.bind (defined_symbol names decl) (fun symbol ->
          Symbols.find_opt symbol ctx.definitions
          |> Option.map (fun definition -> (symbol, definition)))
    with
    | Some (symbol, definition) -> check_constexpr ctx st symbol definition
    | None -> function_ st names decl
  in
  let functions =
    decls
    |> List.filter_map (function Decl_fn decl -> function_of decl | _ -> None)
  in
  functions
  |> List.concat_map Failures.in_function
  |> List.iter (fun ({ at; undefined } : Failures.t) ->
      report st (Errors.always_fails at undefined));
  (variables, functions)

let definitions ctx st bodies =
  let variables, functions =
    List.map (definitions_in ctx st) bodies |> List.split
  in
  (List.concat variables, List.concat functions)

(* The body of a functor is checked where it is written, as a file of its own. *)
let functors ctx st module_ decls =
  Modules.written_functors decls module_
  |> List.filter_map (fun ({ functor_id; _ } as functor_ : Modules.functor_) ->
      match Modules.bodies_of_functor functor_ module_ with
      | [] -> None
      | bodies ->
          let variables, functions = definitions ctx st bodies in
          Some ({ functor_id; functions; variables } : Typed.functor_))

(* [definitions] is for what is outside of the functors. *)
let check_with ~definitions target module_ ~resolved ~interface ~calls file =
  let decls = File.decls file in
  let bodies = Modules.bodies_of_file decls module_ in
  let ctx =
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
      definitions = constexpr_definitions bodies;
      progress = Symbols.empty;
    }
  in
  let st =
    create target (Modules.id module_) ~resolved ~interface
      ~constant:(constant_in_function target)
      ~call:(call_at_compile_time ctx)
      ~addressed:(Uses.addressed resolved (syntax file))
  in
  let variables, functions = definitions ctx st bodies in
  let functors = functors ctx st module_ decls in
  let { structs; diagnostics; names } = finish st in
  let typed : Typed.t =
    {
      module_id = Modules.id module_;
      next_index = Resolve.next_index resolved;
      functions;
      variables;
      functors;
      structs;
      names;
    }
  in
  (typed, diagnostics)

let run = check_with ~definitions
let functors_of = check_with ~definitions:(fun _ _ _ -> ([], [])) ~calls:Skip
