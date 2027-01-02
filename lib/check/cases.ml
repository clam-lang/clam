open Ast
open State

type operand = { value : Typed.expr; place : Ty.slot option }

type t = {
  case : Typed.case;
  span : Source.Span.t;
  binding : binding option;
  payload : Ty.slot;
}

let case_value st ~(ty : Ty.t) e =
  let found = Expression.infer st e in
  let value =
    match found.ty with
    | Floating _ when Ty.is_arithmetic ty ->
        reject st e (fun span -> Errors.not_an_integer span found.ty)
    | _ -> Expression.require st e ~expected:ty found
  in
  match Expression.required_integer st e ~written_as:found.ty value with
  | Ok value -> Some (Typed.Value value)
  | Error error ->
      Errors.case_not_constant (expr_span e) error |> Option.iter (report st);
      None

let bound_token = function Copy token | Pointer_to token -> token

(* A label of a `switch` on an enum union names a case of its type. *)
let union_case st (ty : Ty.t) id pattern =
  match Case_pattern.name pattern with
  | None -> None
  | Some token -> (
      let name = Option.value (Token.name token) ~default:"" in
      let found = Expression.find_member st id name in
      Expression.note_member st token found;
      match found with
      | Some { member; slot; _ } ->
          Some (Typed.Case member, Case_pattern.binding pattern, slot)
      | None ->
          report st (Errors.no_case token.span name ty);
          None)

let case_of st (ty : Ty.t) label :
    (Typed.case * binding option * Ty.slot) option =
  let nothing = Ty.mutable_ Void in
  match (label, ty) with
  | Label_default, _ -> Some (Default, None, nothing)
  | Label_pattern pattern, Enum_union id -> union_case st ty id pattern
  | Label_pattern _, Error -> None
  | Label_pattern pattern, _ ->
      report_at st (span pattern) (fun span -> Errors.case_of_other span ty);
      None
  | Label_value e, Enum_union _ ->
      report_expr st e (fun span -> Errors.not_a_case_label span ty);
      None
  | Label_value e, _ ->
      case_value st ~ty e |> Option.map (fun case -> (case, None, nothing))

let read st ({ value = { ty; _ }; _ } : operand) node =
  report_all st (Interface.Annotation.attributes (Case_label.attributes node));
  let found = Case_label.label node |> Option.and_then (case_of st ty) in
  match (found, span node) with
  | Some (case, binding, payload), Some span ->
      Some { case; span; binding; payload }
  | _ -> None

module By_case = Map.Make (struct
  type t = Typed.case

  let compare = Stdlib.compare
end)

let report_repeated st cases =
  let check earlier { case; span; _ } =
    match By_case.find_opt case earlier with
    | Some first ->
        report st
          (match case with
          | Value _ | Case _ -> Errors.case_twice span ~earlier:first
          | Default -> Errors.default_twice span ~earlier:first);
        earlier
    | None -> By_case.add case span earlier
  in
  ignore (List.fold ~init:By_case.empty check cases)

module Values = Set.Make (Z)
module Indexes = Set.Make (Int)

(* The enumerators that no case is for, by the first name of each value. In

     type Color = enum { Red, Crimson = 0, Green };

   a `case Crimson:` is also for `Red`, and only `Green` is left. *)
let missing_enumerators st enum cases =
  let values =
    cases
    |> List.filter_map (fun { case; _ } ->
        match case with
        | Typed.Value (Int_value { value; _ }) -> Some value
        | Value _ | Case _ | Default -> None)
    |> Values.of_list
  in
  let check (covered, missing) ({ name; value } : Ty.enumerator) =
    if Values.mem value covered then (covered, missing)
    else (Values.add value covered, name :: missing)
  in
  let _, missing =
    State.enumerators st enum |> List.fold ~init:(values, []) check
  in
  List.rev missing

let missing_cases st id cases =
  let covered =
    cases
    |> List.filter_map (fun { case; _ } ->
        match case with
        | Typed.Case member -> Some member.index
        | Value _ | Default -> None)
    |> Indexes.of_list
  in
  Ty.all_members (structs st) id
  |> Iarray.to_list
  |> List.mapi (fun index ({ name; _ } : Ty.member) -> (index, name))
  |> List.filter (fun (index, _) -> not (Indexes.mem index covered))
  |> List.filter_map (fun (_, name) -> name)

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
  | Function _ | Struct _ | Union _ | Abstract _ | Array _ | Slice _ | Error ->
      Nothing

type bound = { token : Token.t; ty : Ty.t; case : Typed.member; by : Typed.by }

let binds { binding; _ } = Option.is_some binding

let bound_type st { place; _ } binding ~case (payload : Ty.slot) ~is_alone :
    Ty.t =
  let rejected diagnostic : Ty.t =
    report st (diagnostic (bound_token binding).span);
    Error
  in
  match (binding, payload.ty, place) with
  | _ when not is_alone -> rejected Errors.shared_binding
  | _, Void, _ -> rejected (fun span -> Errors.binds_nothing span case)
  | Copy _, ty, _ -> Ty.drop_outer_restrict ty
  | Pointer_to _, _, Some outer ->
      Parts.member (layout_of_complete st) ~outer payload |> Ty.pointer_to
  | Pointer_to _, _, None -> rejected Errors.pointer_into_value

let bound st operand cases =
  let is_alone = match cases with [ _ ] -> true | _ -> false in
  cases
  |> List.filter_map (fun { case; binding; payload; _ } ->
      match (case, binding) with
      | Typed.Case case, Some binding ->
          let ty = bound_type st operand binding ~case payload ~is_alone in
          let by : Typed.by =
            match binding with Copy _ -> Copy | Pointer_to _ -> Pointer_to
          in
          Some { token = bound_token binding; ty; case; by }
      | (Value _ | Case _ | Default), _ -> None)
