open Ast
open State

(* [Resolve] does not look up the types in a function's header. *)
let type_named (st : State.t) module_ path : Interface.Elaborate.about_param =
  match ((Modules.lookup ~loaded:st.loaded path module_).found, span path) with
  | Ok (Some { symbol; _ }), Some used_at ->
      st.declarations.type_ symbol ~used_at
      |> Option.fold ~none:Interface.Elaborate.nothing_about_param
           ~some:(fun (slot : Ty.slot) : Interface.Elaborate.about_param ->
             { qualifiers = Ty.qualifiers slot; alignment = slot.alignment })
  | (Ok _ | Error _), _ -> Interface.Elaborate.nothing_about_param

let param (st : State.t) module_ p ty : Typed.param =
  let { Interface.Elaborate.qualifiers; alignment } =
    match Param.ty p with
    | Some written when not (Ty.is_error ty) ->
        Interface.Elaborate.about_param written ~named:(type_named st module_)
    | Some _ | None -> Interface.Elaborate.nothing_about_param
  in
  let slot = Ty.qualify qualifiers (Ty.mutable_ ty) |> Ty.aligned alignment in
  { symbol = bind st (Param.name p) slot; slot }

(* For a body whose end can be reached. *)
let check_end st ({ name; result; returns } : Statement.function_) body =
  let report = report_at st (closing_brace body) in
  match (returns, result) with
  | Never_returns, _ ->
      report (fun span -> Errors.noreturn_can_return span name)
  | Returns, (Void | Error) -> ()
  | ( Returns,
      ( Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ ) ) ->
      report (fun span -> Errors.end_without_return span result)

let body (st : State.t) function_ block =
  Flow.start st.flow;
  let body = Statement.body st function_ block in
  if Flow.is_reachable st.flow then check_end st function_ block;
  body

(* What a body takes and returns must have a size. *)
let sized st node ty =
  match State.without_size st ty with
  | Some diagnostic ->
      report_at st (Option.bind node span) diagnostic;
      Ty.Error
  | None -> ty

let check st module_ decl : Typed.fn option =
  let name = Fn_decl.name decl in
  match (Fn_decl.body decl, name, State.top_level st module_ name) with
  | ( Some block,
      Some { span; _ },
      Some (symbol, Function { signature = { params; result; _ }; returns; _ })
    )
    when List.compare_length_with (Fn_decl.params decl) (Iarray.length params)
         = 0 ->
      let sized_param p ty = sized st (Param.ty p) ty |> param st module_ p in
      let params =
        List.map2 sized_param (Fn_decl.params decl) (Iarray.to_list params)
      in
      let result = sized st (Fn_decl.result decl) result in
      let { Source.Span.stop; _ } = node_span block in
      let closing_brace = Source.Span.make (Source.Offset.add stop (-1)) stop in
      Some
        {
          symbol;
          params;
          result;
          body = body st { name = Symbol.name symbol; result; returns } block;
          span;
          closing_brace;
        }
  | _ -> None
