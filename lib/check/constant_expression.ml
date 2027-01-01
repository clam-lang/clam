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
  match (value.ty, Constant.required ~call:st.call value) with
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
let constant_value st ~(declared : Ty.slot) e : Interface.evaluation =
  if Ty.is_error declared.ty then Evaluation_reported
  else if not (has_constant_type declared.ty) then (
    report st (constant_type_not_implemented (expr_span e) declared.ty);
    Evaluation_reported)
  else
    let typed = Expression.expr st ~expected:declared.ty e in
    match Constant.required ~call:st.call typed with
    | Ok value -> Evaluates_to (constant_of_value ~declared:declared.ty value)
    | Error (Call_failed { failure = Being_checked _; _ }) ->
        Needs_function_being_checked
    | Error
        ((Not_constant | Undefined _ | Already_reported | Call_failed _) as
         error) ->
        Errors.constant_not_constant (expr_span e) error
        |> Option.iter (report st);
        Evaluation_reported

(* What [symbol] is in a constant in a function. An enumerator whose body is
   being read is an integer, and a parameter or a local variable is no
   constant. *)
let name_in_function (st : State.t) symbol ~used_at : Interface.name_in_constant
    =
  match
    (Symbols.find_opt symbol st.constants, Symbols.find_opt symbol st.being_read)
  with
  | Some constant, _ -> Has_value constant
  | None, Some value -> Interface.enumerator_being_read value
  | None, None when Symbols.mem symbol st.locals -> Not_constant
  | None, None when is_type st symbol -> Type_name
  | None, None ->
      st.declarations.value symbol ~used_at
      |> Option.fold ~none:Interface.Reported ~some:Interface.in_constant

(* What a constant needs of what is around it, beside the names in it. *)
type around = {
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
 fun target module_id { origin = _; call; bodies; aligned_typedef } ~resolved
     ~named ~not_constant e check ->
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
      create target module_id ~resolved
        ~declarations:{ declarations with aligned_typedef }
        ~bodies ~constant:(in_type target)
        ~call:(fun _ -> call)
        ~addressed:(lazy Symbol.Set.empty)
        ~kept:nothing_kept
    in
    let found = check st in
    (found, (finish st).diagnostics)

(* A constant in a type in a function, as `int[N]`. Its names were resolved
   with the function's. *)
and in_type target (outer : State.t) purpose e : Interface.Elaborate.evaluated =
  let named path =
    match (Resolve.use path outer.resolved, span path) with
    | Some symbol, Some used_at -> name_in_function outer symbol ~used_at
    | None, _ | _, None -> Interface.Reported
  in
  let found, diagnostics =
    checked_alone target
      (Symbol.Module_id.built_in "<constant>")
      {
        origin = Resolve.origin outer.resolved;
        call = outer.call;
        bodies = bodies outer;
        aligned_typedef = outer.declarations.aligned_typedef;
      }
      ~resolved:outer.resolved ~named
      ~not_constant:(fun span -> not_a_constant purpose span Not_constant)
      e
      (fun st -> integer_constant st purpose e)
  in
  { found; diagnostics }

(* A constant at module level, whose names are resolved in [scope] here. *)
let evaluated_at_module_level target ({ origin; _ } as around) scope ~named
    ~not_constant e check =
  let resolved, resolve_diagnostics = Resolve.in_initializer scope origin e in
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

let initializer_ target around scope ~named ~declared e :
    Interface.evaluated_constant =
  let found, diagnostics =
    evaluated_at_module_level target around scope ~named
      ~not_constant:(fun span -> Errors.constant_not_constant span Not_constant)
      e
      (fun st -> Some (constant_value st ~declared e))
  in
  { found = Option.value found ~default:Evaluation_reported; diagnostics }
