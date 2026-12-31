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

(* Other constants can be named when there is `constexpr`. *)
let names_other_than names e =
  let is_known path =
    match Path.segments path with
    | [ token ] ->
        Token.name token
        |> Option.exists (fun name -> String.Map.mem name names)
    | _ -> false
  in
  find_all
    (fun node ->
      match Ast.expr node with
      | Some (Expr_path e) -> (
          match Expr_path.path e with
          | Some path when is_known path -> None
          | Some path -> span path
          | None -> None)
      | _ -> (
          match Cst.Node.kind node with
          | Cst.TyName -> Cst.Node.span node
          | _ -> None))
    (expr_syntax e)

let name_in_constant (use : Interface.Elaborate.use) span =
  Diagnostic.not_implemented span
    (match use with
    | Length -> "a name in the length of an array is"
    | Index -> "a name in a designator of a `T[*]` is"
    | Enumerator ->
        "a name in the value of an enumerator, other than one before it, is"
    | Width -> "a name in the width of a bit-field is")

let not_a_constant (use : Interface.Elaborate.use) =
  match use with
  | Length -> Errors.length_not_constant
  | Index -> Errors.index_not_constant
  | Enumerator -> Errors.enumerator_not_constant
  | Width -> Errors.width_not_constant

let integer_constant st use e : Integer.typed_value option =
  let value = Expression.infer st e in
  match (value.ty, Constant.eval value) with
  | Integer ty, Ok constant -> Some { ty; value = Constant.int_of constant }
  | Bool, Ok constant ->
      Some { ty = Integer.int; value = Constant.int_of constant }
  | (Integer _ | Bool), Error error ->
      not_a_constant use (expr_span e) error |> Option.iter (report st);
      None
  | Error, _ -> None
  | ty, _ ->
      report_expr st e (fun span -> Errors.not_an_integer span ty);
      None

(* An interface with only the names that a constant expression can have in it.
   For `Small * 4` in

     type Size = enum { Small = 1, Large = Small * 4 };

   it has one value: `Small`, an `int` of 1. The expression is then resolved and
   checked as any other, in a module that has nothing else. *)
let constants module_id names =
  let add interface (index, (name, known)) =
    let symbol = Symbol.make module_id ~index name in
    let kind = Interface.Constant (Integer_constant known) in
    let values =
      Symbols.add symbol
        { Interface.kind; linkage = Native }
        interface.Interface.values
    in
    { interface with values }
  in
  String.Map.bindings names
  |> List.mapi (fun index named -> (index, named))
  |> List.fold ~init:Interface.empty add

(* A long enum would take quadratic time if every value had a scope with all the
   names before it. *)
let only_written_in e names =
  let path node =
    match Ast.expr node with
    | Some (Expr_path e) -> Expr_path.path e
    | _ -> None
  in
  let written =
    find_all path (expr_syntax e)
    |> List.concat_map Path.segments
    |> List.filter_map Token.name
  in
  written
  |> List.filter_map (fun name ->
      String.Map.find_opt name names |> Option.map (fun known -> (name, known)))
  |> String.Map.of_list

let rec constant target use ~names e : Interface.Elaborate.evaluated =
  let names = only_written_in e names in
  match names_other_than names e with
  | _ :: _ as unknown ->
      { found = None; diagnostics = List.map (name_in_constant use) unknown }
  | [] ->
      let module_id = Symbol.Module_id.built_in "<constant>" in
      let interface = constants module_id names in
      let symbols =
        List.map (fun (symbol, _) -> symbol) (Symbols.bindings interface.values)
      in
      let resolved, diagnostics = Resolve.in_expression symbols e in
      let st =
        create target module_id ~resolved ~interface ~constant:(constant target)
          ~addressed:Symbol.Set.empty
      in
      let found = integer_constant st use e in
      { found; diagnostics = diagnostics @ (finish st).diagnostics }

(* The types that [e] names, as the `Colour` of `(Colour)1`. *)
let types_in scope e =
  find_all Ast.path (expr_syntax e)
  |> List.filter_map (fun path ->
      match Modules.lookup path scope with
      | Ok (Some { kind = Type; _ }) -> span path
      | Ok (Some { kind = Function | Variable | Constant; _ })
      | Ok None
      | Error _ ->
          None)

(* What a constant can be of, and what it is then:

     constexpr int LIMIT = 64;            Integer_constant
     constexpr bool VERBOSE = true;       Bool_constant

   A struct, an array or a pointer needs an object in the C, which is not
   implemented. An enum is not yet either: its [Enumerator] would be taken for
   one of the enum, which [Matching] compares with the enum and not alone.
   [has_constant_type] has kept to the types above, and the initializer has been
   converted to the declared type, so the value is one of those types, and an
   [Int_value] has the declared type as its own. *)
let constant_of_value : Typed.constant -> Interface.constant = function
  | Int_value { ty; value } -> Integer_constant { ty; value }
  | Floating_value { ty; value } -> Floating_constant { ty; value }
  | Bool_value value -> Bool_constant value
  | Null_value _ -> Null
  | Function_address _ | Address _ | Text_value _ | Array_value _ | Zero_value
  | Slice_value _ | Struct_value _ | Union_value _ | Case_value _ ->
      failwith "a constant of a type that a constant cannot have"

let has_constant_type : Ty.t -> bool = function
  | Integer _ | Floating _ | Bool | Nullptr -> true
  | Error | Enum _ | Void | Pointer _ | Optional _ | Function _ | Struct _
  | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ ->
      false

let constant_type_not_implemented span ty =
  Diagnostic.not_implemented span
    (Format.asprintf "a `constexpr` constant of type `%a` is" Ty.pp ty)

let type_in_constant span =
  Diagnostic.not_implemented span "a type name in the value of a constant is"

(* The initializer is checked in a module that has only the values that it names,
   as [constants] does for a type. [value_of] evaluates a constant that it names
   first. One that has no value has been reported. *)
let rec eval_const target scope ~value_of ~declared e :
    Interface.evaluated_constant =
  let resolved, resolve_diagnostics = Resolve.in_initializer scope e in
  match types_in scope e with
  | _ :: _ as types ->
      {
        found = None;
        diagnostics = resolve_diagnostics @ List.map type_in_constant types;
      }
  | [] ->
      let values =
        find_all Ast.path (expr_syntax e)
        |> List.filter_map (fun path ->
            Resolve.use path resolved
            |> Option.and_then (fun symbol ->
                value_of symbol |> Option.map (fun value -> (symbol, value))))
        |> Symbols.of_list
      in
      let interface = { Interface.empty with values } in
      let st =
        create target (Modules.id scope) ~resolved ~interface
          ~constant:(constant target) ~addressed:Symbol.Set.empty
      in
      let found = constant_value st ~declared e in
      { found; diagnostics = resolve_diagnostics @ (finish st).diagnostics }

(* A type that a constant cannot have is reported before the initializer is
   checked, which could need the members of a struct. *)
and constant_value st ~(declared : Ty.slot) e =
  if Ty.is_error declared.ty then None
  else if not (has_constant_type declared.ty) then (
    report st (constant_type_not_implemented (expr_span e) declared.ty);
    None)
  else
    let typed = Expression.expr st ~expected:declared.ty e in
    match Constant.eval typed with
    | Ok value -> Some (constant_of_value value)
    | Error error ->
        Errors.constant_not_constant (expr_span e) error
        |> Option.iter (report st);
        None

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
      ~constant:(constant target)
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
