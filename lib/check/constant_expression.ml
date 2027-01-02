open Ast
open State

let not_a_constant (purpose : Interface.Elaborate.constant_purpose) =
  match purpose with
  | Length -> Errors.length_not_constant
  | Index -> Errors.index_not_constant
  | Enumerator -> Errors.enumerator_not_constant
  | Width -> Errors.width_not_constant

let integer_constant st purpose e : Integer.typed_value option =
  let value = Expression.infer st e in
  match
    (value.ty, Expression.required_integer st e ~written_as:value.ty value)
  with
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
  | _, Floating_value { ty; value } ->
      Floating_constant { ty; value; origin = Clam_constant }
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

(* A number that is written as one floating literal, as the `0.1` of `(0.1)`. *)
let floating_literal (st : State.t) e =
  match Uses.without_parens e with
  | Expr_lit literal -> (
      match Expr_lit.tokens literal with
      | [ { kind = Float_const text; _ } ] -> (
          match Literal.floating text ~long_double:st.target.long_double with
          | Number (Real real) -> Some real
          | Number (Whole _) | Not_implemented _ | Wrong _ | Malformed -> None)
      | _ -> None)
  | _ -> None

(* `0.1f` for `0.1` and a `float`. There is none for `1e-60`, as `1e-60f` is
   zero. *)
let literal_as st e (ty : Ty.t) =
  match ty with
  | Floating ty ->
      let suffix =
        match ty with Float -> "f" | Double -> "" | Long_double _ -> "L"
      in
      floating_literal st e
      |> Option.and_then (fun ({ digits; _ } : Literal.real) ->
          if Floating.compare Eq (Floating.of_literal ty digits) Floating.zero
          then None
          else Some (digits ^ suffix))
  | Integer _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Function _
  | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _
  | Error ->
      None

(* [value], which is not negative, as a literal. C gives one with no suffix only
   a signed type, so one from 2 to the power 63 on needs a `u`. *)
let integer_literal value =
  let digits = Z.to_string value in
  match Literal.integer digits with
  | Number (Whole whole) when Option.is_none (Literal.integer_type whole) ->
      digits ^ "u"
  | Number (Whole _ | Real _) | Not_implemented _ | Wrong _ | Malformed ->
      digits

(* `2` for `2.0` and an `int`. A `bool` has no literal that is a number. *)
let integer_as st e (ty : Ty.t) =
  match ty with
  | Integer ty ->
      floating_literal st e
      |> Option.and_then (fun ({ digits; ty = floating } : Literal.real) ->
          Floating.to_integer ty (Floating.of_literal floating digits))
      |> Option.map integer_literal
  | Bool | Floating _ | Void | Pointer _ | Optional _ | Nullptr | Function _
  | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _
  | Error ->
      None

let ( let* ) = Result.bind

(* The number [found], the value of [e], as the constant of the type [declared]
   that it must be exactly. *)
let exact_number (st : State.t) ~(declared : Ty.t) e (found : Typed.expr) =
  let* written = Constant.required ~call:st.call found in
  let converted = Constant.convert declared written in
  let changes error =
    report_expr st e error;
    Error Constant.Already_reported
  in
  match (Constant.exactness written ~into:declared, converted) with
  | Exact, _ -> Result.map (constant_of_value ~declared) converted
  | Not_an_integer, _ ->
      let help : Errors.integer_help =
        match (integer_as st e declared, converted) with
        | Some integer, _ -> Write_integer integer
        | None, Ok _ -> Write_cast
        | None, Error _ -> No_integer
      in
      changes (fun span ->
          Errors.constexpr_from_floating span ~help ~expected:declared
            ~found:found.ty)
  | Another_number, Ok becomes ->
      changes (fun span -> Errors.constexpr_does_not_fit span ~becomes declared)
  | Rounded, Ok becomes ->
      changes (fun span ->
          Errors.constexpr_rounded span ~becomes
            ~literal:(literal_as st e declared) declared)
  | (Another_number | Rounded), Error error -> Error error

let evaluate (st : State.t) ~declared e : Expression.unconverted -> _ = function
  | Number found -> exact_number st ~declared e found
  | As_required value ->
      Constant.required ~call:st.call value
      |> Result.map (constant_of_value ~declared)

(* The qualifier that [slot] has and a constant must not have, as C23 says
   (6.7.2). It is `restrict` only on the constant itself: a pointer to a
   `restrict` pointer is fine. *)
let forbidden_qualifier ({ ty; access; _ } : Ty.slot) =
  match (access.volatility, Ty.aliasing ty) with
  | Volatile, _ -> Some `Volatile
  | Stable, Restrict -> Some `Restrict
  | Stable, May_alias -> None

(* The value of [e] as the constant that is declared as [declared] at [name],
   where [checked] gives [e] as it is checked for
   that type. A type that a constant cannot have is
   reported before the initializer is checked, which could need the members of a
   struct. *)
let constant_value st ~name ~(declared : Ty.slot) e checked =
  let reject diagnostic =
    report st diagnostic;
    Error Constant.Already_reported
  in
  match forbidden_qualifier declared with
  | _ when Ty.is_error declared.ty -> Error Constant.Already_reported
  | Some qualifier -> reject (Errors.qualified_constexpr name qualifier)
  | None when not (has_constant_type declared.ty) ->
      reject (constant_type_not_implemented (expr_span e) declared.ty)
  | None -> evaluate st ~declared:declared.ty e (checked ())

let value_as st ~name ~(declared : Ty.slot) e =
  constant_value st ~name ~declared e (fun () ->
      Expression.unconverted_expr st ~expected:declared.ty e)

let report_not_constant st e error =
  Errors.constant_not_constant (expr_span e) error |> Option.iter (report st)

let initializer_value st ~name ~declared e : Interface.evaluation =
  match value_as st ~name ~declared e with
  | Ok constant -> Evaluates_to constant
  | Error (Call_failed { failure = Being_checked _; _ }) ->
      Needs_function_being_checked
  | Error
      (( Not_constant | Forbidden _ | Undefined _ | Already_reported
       | Call_failed _ ) as error) ->
      report_not_constant st e error;
      Evaluation_reported

(* What [symbol] is in a constant in a function. An enumerator whose body is
   being read is an integer, and a parameter or a local variable is no
   constant. A constant that is [Being_evaluated] needs itself, and has no value
   then, so that the cycle is reported once. *)
let name_in_function (st : State.t) symbol ~used_at : Interface.name_in_constant
    =
  match
    (Symbols.find_opt symbol st.constants, Symbols.find_opt symbol st.being_read)
  with
  | Some (Evaluated (Some constant)), _ -> Has_value constant
  | Some (Evaluated None), _ -> Reported
  | Some (Being_evaluated { name }), _ ->
      set_constant st symbol (Evaluated None);
      report st
        (Interface.Elaborate.cycle_in_constant (Symbol.name symbol) name);
      Reported
  | None, Some value -> Interface.enumerator_being_read value
  | None, None when Symbols.mem symbol st.locals -> Not_constant
  | None, None when is_type st symbol -> Type_name
  | None, None ->
      st.declarations.value symbol ~used_at
      |> Option.fold ~none:Interface.Reported ~some:Interface.in_constant

(* What a constant needs of what is around it, beside the names in it. *)
type around = {
  loaded : Modules.Loaded.t;  (** the files that the module reaches *)
  origin : Symbol.Body_id.origin;  (** of the file *)
  call : Constant.call;
  bodies : Interface.Elaborate.bodies;
  aligned_typedef : Ty.slot -> string option;
}

(* [e] is checked by [check] as any other expression, in a module that has only
   the constants and the functions that it names. For `Small * 4` in

     type Size = enum { Small = 1, Large = Small * 4 };

   that is one value: `Small`, an `int` of 1. So the types of a module's
   interface can be known before the bodies of its functions, but for those that
   a constant calls, which [around] runs. [named] says what each path in [e] is,
   and [resolved] has its symbol. A name of a type is not implemented. One of a
   variable is reported by [not_constant], at the name. *)
let rec checked_alone :
    'a.
    Target.t ->
    Symbol.Module_id.t ->
    around ->
    resolved:Resolve.t ->
    named:Interface.names_in_constant ->
    not_constant:(Source.Span.t -> Diagnostic.t option) ->
    Ast.expr ->
    (State.t -> 'a option) ->
    'a option * Diagnostic.t list =
 fun target module_id { loaded; origin = _; call; bodies; aligned_typedef }
     ~resolved ~named ~not_constant e check ->
  let names =
    find_all Ast.path (expr_syntax e)
    |> List.map (fun path -> (path, (named path : Interface.name_in_constant)))
  in
  let rejected (path, (named : Interface.name_in_constant)) =
    match (named, span path) with
    | Type_name, Some span -> Some (type_in_constant span)
    | Not_constant, Some span -> not_constant span
    | (Type_name | Not_constant), None
    | (Has_value _ | Function_name _ | Reported), _ ->
        None
  in
  let has_value (_, (named : Interface.name_in_constant)) =
    match named with
    | Has_value _ | Function_name _ -> true
    | Not_constant | Type_name | Reported -> false
  in
  if not (List.for_all has_value names) then
    (None, List.filter_map rejected names)
  else
    let value (path, (named : Interface.name_in_constant)) =
      let declared kind =
        Resolve.use path resolved
        |> Option.map (fun symbol ->
            (symbol, { Interface.kind; linkage = Native }))
      in
      match named with
      | Has_value constant -> declared (Constant constant)
      | Function_name function_ -> declared (Function function_)
      | Not_constant | Type_name | Reported -> None
    in
    let values = List.filter_map value names |> Symbols.of_list in
    let declarations =
      Interface.declarations ~real:None { Interface.empty with values }
    in
    let st =
      create target module_id ~loaded ~resolved
        ~declarations:{ declarations with aligned_typedef }
        ~bodies ~constant:in_type
        ~call:(fun _ -> call)
        ~addressed:(lazy Symbol.Set.empty)
        ~kept:nothing_kept
    in
    let found = check st in
    (found, (finish st).diagnostics)

(* A constant in a function. Its names were resolved with the function's. *)
and in_function :
    'a.
    State.t ->
    not_constant:(Source.Span.t -> Diagnostic.t option) ->
    Ast.expr ->
    (State.t -> 'a option) ->
    'a option * Diagnostic.t list =
 fun outer ~not_constant e check ->
  let named path =
    match (Resolve.use path outer.resolved, span path) with
    | Some symbol, Some used_at -> name_in_function outer symbol ~used_at
    | None, _ | _, None -> Interface.Reported
  in
  checked_alone outer.target
    (Symbol.Module_id.built_in "<constant>")
    {
      loaded = outer.loaded;
      origin = Resolve.origin outer.resolved;
      call = outer.call;
      bodies = bodies outer;
      aligned_typedef = outer.declarations.aligned_typedef;
    }
    ~resolved:outer.resolved ~named ~not_constant e check

and in_type st purpose e : Interface.Elaborate.evaluated =
  let found, diagnostics =
    in_function st
      ~not_constant:(fun span -> not_a_constant purpose span Not_constant)
      e
      (fun st -> integer_constant st purpose e)
  in
  { found; diagnostics }

type type_of_local = Declared of Ty.slot | Inferred_by of Ast.var_decl

(* The value of the local constant at [name], where [inner] has only what [e]
   names. An inferred type is that of [e], so nothing is converted. *)
let local_value (outer : State.t) (inner : State.t) ~name type_ e =
  match type_ with
  | Declared declared -> value_as inner ~name ~declared e
  | Inferred_by decl ->
      let found =
        Expression.infer_non_void inner ~within:(expr_span e) (Some e)
      in
      let declared =
        Interface.Elaborate.inferred outer.elaborate decl ~from:e found.ty
      in
      constant_value inner ~name ~declared e (fun () -> As_required found)

let local (st : State.t) symbol ~(name : Token.t) type_ e =
  set_constant st symbol (Being_evaluated { name = name.span });
  let constant, diagnostics =
    in_function st
      ~not_constant:(fun span -> Errors.constant_not_constant span Not_constant)
      e
      (fun inner ->
        match local_value st inner ~name:name.span type_ e with
        | Ok constant -> Some constant
        | Error error ->
            report_not_constant inner e error;
            None)
  in
  report_all st diagnostics;
  set_constant st symbol (Evaluated constant);
  constant

(* A constant at module level, whose names are resolved in [scope] here. *)
let evaluated_at_module_level target ({ loaded; origin; _ } as around) scope
    ~named ~not_constant e check =
  let resolved, resolve_diagnostics =
    Resolve.in_initializer ~loaded scope origin e
  in
  let found, diagnostics =
    checked_alone target (Modules.id scope) around ~resolved ~named
      ~not_constant e check
  in
  (found, resolve_diagnostics @ diagnostics)

let at_module_level target around scope ~named purpose e :
    Interface.Elaborate.evaluated =
  let found, diagnostics =
    evaluated_at_module_level target around scope ~named
      ~not_constant:(fun span -> not_a_constant purpose span Not_constant)
      e
      (fun st -> integer_constant st purpose e)
  in
  { found; diagnostics }

let initializer_ target around scope ~named ~name ~declared e :
    Interface.evaluated_constant =
  let found, diagnostics =
    evaluated_at_module_level target around scope ~named
      ~not_constant:(fun span -> Errors.constant_not_constant span Not_constant)
      e
      (fun st -> Some (initializer_value st ~name ~declared e))
  in
  { found = Option.value found ~default:Evaluation_reported; diagnostics }
