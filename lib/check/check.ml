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
  | Some block, Some { span; _ }, Some (symbol, Function { params; result; _ })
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
  match Constant.eval value with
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

(* [e] is checked by [check] as any other expression, in a module that has only
   the constants that it names. For `Small * 4` in

     type Size = enum { Small = 1, Large = Small * 4 };

   that is one value: `Small`, an `int` of 1. That is why the types of a
   module's interface can be known before its bodies are resolved. [named] says
   what each path in [e] is, and [resolved] has its symbol. A name of a type is
   not implemented, and one of a function or a variable is reported by
   [not_constant], at the name. *)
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
  let rejected (path, (named : Interface.name_in_constant)) =
    match (named, span path) with
    | Type_name, Some span -> Some (type_in_constant span)
    | Not_constant, Some span -> not_constant span
    | (Type_name | Not_constant), None | (Has_value _ | Reported), _ -> None
  in
  let has_value (_, (named : Interface.name_in_constant)) =
    match named with
    | Has_value _ -> true
    | Not_constant | Type_name | Reported -> false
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
      | Not_constant | Type_name | Reported -> None
    in
    let values = List.filter_map value names |> Symbols.of_list in
    let st =
      create target module_id ~resolved
        ~interface:{ Interface.empty with values }
        ~constant:(constant_in_function target)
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

(* The variables and the functions that [body] declares. *)
let definitions_in st ({ names; owner; decls } : Modules.body) =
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
      | Decl_fn decl -> function_ st names decl
      | _ -> None)
  in
  functions
  |> List.concat_map Failures.in_function
  |> List.iter (fun ({ at; undefined } : Failures.t) ->
      report st (Errors.always_fails at undefined));
  (variables, functions)

let definitions st bodies =
  let variables, functions =
    List.map (definitions_in st) bodies |> List.split
  in
  (List.concat variables, List.concat functions)

(* The body of a functor is checked where it is written, as a file of its own. *)
let functors st module_ decls =
  Modules.written_functors decls module_
  |> List.filter_map (fun ({ functor_id; _ } as functor_ : Modules.functor_) ->
      match Modules.bodies_of_functor functor_ module_ with
      | [] -> None
      | bodies ->
          let variables, functions = definitions st bodies in
          Some ({ functor_id; functions; variables } : Typed.functor_))

(* [definitions] is for what is outside of the functors. *)
let check_with ~definitions target module_ ~resolved ~interface file =
  let st =
    create target (Modules.id module_) ~resolved ~interface
      ~constant:(constant_in_function target)
      ~addressed:(Uses.addressed resolved (syntax file))
  in
  let decls = File.decls file in
  let variables, functions =
    definitions st (Modules.bodies_of_file decls module_)
  in
  let functors = functors st module_ decls in
  let { structs; diagnostics; members } = finish st in
  let typed : Typed.t =
    {
      module_id = Modules.id module_;
      next_index = Resolve.next_index resolved;
      functions;
      variables;
      functors;
      structs;
      members;
    }
  in
  (typed, diagnostics)

let run = check_with ~definitions
let functors_of = check_with ~definitions:(fun _ _ -> ([], []))
