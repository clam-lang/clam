open Ast
open State

type operand = { value : Typed.expr; constness : Ty.constness option }

type t = {
  case : Typed.case;
  span : Source.Span.t;
  binding : binding option;
  payload : Ty.slot;
}

let case_value st ~ty e =
  let value = Expression.expr st ~expected:ty e in
  match Constant.eval value with
  | Ok value -> Some (Typed.Value value)
  | Error error ->
      Cst.Node.span (expr_syntax e)
      |> Option.and_then (fun span -> Errors.case_not_constant span error)
      |> Option.iter (report st);
      None

let bound_token = function Copy token | Pointer_to token -> token

(* The label of a `switch` on an enum union names a case of its type. *)
let union_case st (ty : Ty.t) id e (pattern : pattern option) =
  let named name binding =
    match (Path.segments name, span name) with
    | [ token ], Some at -> (
        let text = Option.value (Token.name token) ~default:"" in
        match Expression.find_member st id text with
        | Some (member, payload) -> Some (Typed.Case member, binding, payload)
        | None ->
            report st (Errors.no_case at text ty);
            None)
    | _ -> None
  in
  match pattern with
  | Some { name; binding = Binds_nothing } -> named name None
  | Some { name; binding = Binds binding } -> named name (Some binding)
  | Some { binding = Other_arguments; _ } | None ->
      ignore (reject st e (fun span -> Errors.not_a_case_label span ty));
      None

(* On anything else it is a constant. *)
let constant_case st (ty : Ty.t) e (pattern : pattern option) =
  let undeclared ({ name; _ } : pattern) =
    Resolve.undeclared name st.resolved
  in
  match (ty, pattern) with
  | Error, Some _ -> None
  | _, Some { binding = Binds binding; _ } ->
      report st (Errors.binds_no_case (bound_token binding).span ty);
      None
  | _, (Some { binding = Binds_nothing | Other_arguments; _ } | None) -> (
      match Option.bind pattern undeclared with
      | Some diagnostic ->
          report st diagnostic;
          None
      | None ->
          case_value st ~ty e
          |> Option.map (fun case -> (case, None, Ty.mutable_ Void)))

let read st ({ value = { ty; _ }; _ } : operand) label =
  List.iter (report st)
    (Interface.Annotation.attributes (Case_label.attributes label));
  let pattern = Case_label.pattern label in
  let found =
    match (Case_label.case label, ty) with
    | None, _ -> None
    | Some Default, _ -> Some (Typed.Default, None, Ty.mutable_ Void)
    | Some (Case e), Enum_union id -> union_case st ty id e pattern
    | Some (Case e), _ -> constant_case st ty e pattern
  in
  match (found, span label) with
  | Some (case, binding, payload), Some span ->
      Some { case; span; binding; payload }
  | _ -> None

let report_repeated st cases =
  let check earlier ({ case; span; _ } as this) =
    match List.find_opt (fun other -> other.case = case) earlier with
    | Some { span = first; _ } ->
        report st
          (match case with
          | Value _ | Case _ -> Errors.case_twice span ~earlier:first
          | Default -> Errors.default_twice span ~earlier:first);
        earlier
    | None -> this :: earlier
  in
  ignore (List.fold ~init:[] check cases)

(* The enumerators that no case is for, by the first name of each value. *)
let missing_enumerators st enum cases =
  let is_covered covered value = List.exists (Z.equal value) covered in
  let values =
    cases
    |> List.filter_map (fun { case; _ } ->
        match case with
        | Typed.Value (Int_value { value; _ }) -> Some value
        | Value _ | Case _ | Default -> None)
  in
  let check (covered, missing) ({ name; value } : Ty.enumerator) =
    if is_covered covered value then (covered, missing)
    else (value :: covered, name :: missing)
  in
  let _, missing =
    State.enumerators st enum |> List.fold ~init:(values, []) check
  in
  List.rev missing

let missing_cases st id cases =
  let is_covered index =
    cases
    |> List.exists (fun { case; _ } ->
        match case with
        | Typed.Case member -> member.index = index
        | Value _ | Default -> false)
  in
  Ty.fields (structs st) id
  |> List.mapi (fun index ({ name; _ } : Ty.field) -> (index, name))
  |> List.filter (fun (index, _) -> not (is_covered index))
  |> List.map (fun (_, name) -> name)

let is_default { case; _ } =
  match case with Typed.Default -> true | Value _ | Case _ -> false

let otherwise st ({ value = { ty; _ }; _ } : operand) ~at cases :
    Typed.otherwise =
  let known = List.filter_map Fun.id cases in
  let must_cover missing : Typed.otherwise =
    (match missing with
    (* What was reported may have been for one of them. *)
    | _ :: _ when List.for_all Option.is_some cases ->
        report st (Errors.missing_cases at ty missing)
    | _ -> ());
    Impossible at
  in
  match ty with
  | _ when List.exists is_default known -> Nothing
  | Enum enum -> must_cover (missing_enumerators st enum known)
  | Enum_union id -> must_cover (missing_cases st id known)
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Struct _ | Abstract _ | Array _ | Slice _ | Error ->
      Nothing

type bound = { token : Token.t; ty : Ty.t; case : Typed.member; by : Typed.by }

let binds { binding; _ } = Option.is_some binding

let bound_type st { constness; _ } binding ~name (payload : Ty.slot) ~is_alone :
    Ty.t =
  let rejected diagnostic : Ty.t =
    report st (diagnostic (bound_token binding).span);
    Error
  in
  match (binding, payload.ty, constness) with
  | _ when not is_alone -> rejected Errors.shared_binding
  | _, Void, _ -> rejected (fun span -> Errors.binds_nothing span name)
  | Copy _, ty, _ -> Ty.copied ty
  | Pointer_to _, _, Some constness -> Pointer (Ty.qualify constness payload)
  | Pointer_to _, _, None -> rejected Errors.pointer_into_value

let bound st operand cases =
  let is_alone = match cases with [ _ ] -> true | _ -> false in
  cases
  |> List.filter_map (fun { case; binding; payload; _ } ->
      match (case, binding) with
      | Typed.Case case, Some binding ->
          let ty =
            bound_type st operand binding ~name:case.name payload ~is_alone
          in
          let by : Typed.by =
            match binding with Copy _ -> Copy | Pointer_to _ -> Pointer_to
          in
          Some { token = bound_token binding; ty; case; by }
      | (Value _ | Case _ | Default), _ -> None)
