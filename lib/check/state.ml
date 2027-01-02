module Diagnostic = Source.Diagnostic
module Diagnostics = Source.Diagnostics
module Symbols = Symbol.Map
module Elaborate = Interface.Elaborate

type local_type = Being_defined | Defined of Ty.slot

type local_constant =
  | Being_evaluated of { name : Source.Span.t }
  | Evaluated of Interface.constant option

type kept = {
  locals : Ty.slot Symbols.t;
  constants : local_constant Symbols.t;
  names : Named.name list;
  deprecated_filled : Named.deprecated_member_filled list;
  next_label : int;
}

type t = {
  target : Target.t;
  resolved : Resolve.t;
  loaded : Modules.Loaded.t;
  declarations : Interface.declarations;
  module_id : Symbol.Module_id.t;
  diagnostics : Diagnostics.t;
  mutable elaborate : Elaborate.t;
  mutable locals : Ty.slot Symbols.t;
  mutable local_types : local_type Symbols.t;
  mutable constants : local_constant Symbols.t;
  mutable being_read : (unit -> Integer.typed_value option) Symbols.t;
  mutable next_label : int;
  mutable names : Named.name list;
  mutable deprecated_filled : Named.deprecated_member_filled list;
  mutable casts : Ty.t Source.Span.Map.t;
  flow : Flow.t;
  addressed : Symbol.Set.t Lazy.t;
  call : Constant.call;
}

let report st = Diagnostics.report st.diagnostics
let report_all st = Diagnostics.report_all st.diagnostics
let report_at st = Diagnostics.report_at st.diagnostics
let bodies st = Elaborate.known_bodies st.elaborate
let structs st = Elaborate.structs st.elaborate
let layout_of st = Elaborate.layout_of st.elaborate

let layout_of_complete st ty =
  match layout_of st ty with
  | Some layout -> layout
  | None -> Format.kasprintf failwith "`%a` has no layout" Ty.pp ty

let is_assignable st = Elaborate.is_assignable st.elaborate
let has_zero st = Elaborate.has_zero st.elaborate
let has_size_zero st = Elaborate.has_size_zero st.elaborate
let without_size st ty = Elaborate.without_size st.elaborate ty

let enumerators st ({ id; _ } : Ty.enum) =
  match Ty.Body_id.Map.find_opt id (Elaborate.enums st.elaborate) with
  | Some enumerators -> enumerators
  | None -> failwith "an enum with no body"

let is_type st symbol =
  Symbols.mem symbol st.local_types || st.declarations.is_type symbol

let top_level st module_ (token : Token.t option) =
  match (token, Option.bind token Token.name) with
  | None, _ | _, None -> None
  | Some { span = used_at; _ }, Some name -> (
      match Modules.find name module_ with
      | Some (Known { symbol; _ }) ->
          st.declarations.value symbol ~used_at
          |> Option.map (fun (value : Interface.value) -> (symbol, value.kind))
      | Some (Unknown | Unusable _) | None -> None)

let report_expr st e = report_at st (Ast.expr_span e)

(* A path with no symbol has been reported. *)
let named st path =
  let unknown = Ty.mutable_ Error in
  let reported diagnostic =
    report_at st (Ast.span path) diagnostic;
    unknown
  in
  match (Resolve.use path st.resolved, Ast.span path) with
  | None, _ | _, None -> unknown
  | Some symbol, Some used_at -> (
      match Symbols.find_opt symbol st.local_types with
      | Some (Defined ty) -> ty
      | Some Being_defined -> reported Interface.defined_as_itself
      | None -> (
          match st.declarations.type_ symbol ~used_at with
          | Some ty -> ty
          | None -> reported Interface.not_a_type))

let declare_enumerator st (declared : Elaborate.declared) =
  match declared with
  | Being_read { token; value } ->
      Resolve.definition token st.resolved
      |> Option.iter (fun symbol ->
          st.being_read <- Symbols.add symbol value st.being_read)
  | Read { token; enum; value } ->
      Resolve.definition token st.resolved
      |> Option.iter (fun symbol ->
          let constant = Interface.Enumerator { enum; value } in
          st.constants <-
            Symbols.add symbol (Evaluated (Some constant)) st.constants)

let nothing_kept : kept =
  {
    locals = Symbols.empty;
    constants = Symbols.empty;
    names = [];
    deprecated_filled = [];
    next_label = 0;
  }

let kept ({ locals; constants; names; deprecated_filled; next_label; _ } : t) :
    kept =
  { locals; constants; names; deprecated_filled; next_label }

(* The state has an [Elaborate.t], which calls back to look up a name, and that
   needs the state. So the state is lazy, and is forced once it is there. *)
let create target module_id ~loaded ~resolved ~declarations ~bodies ~constant
    ~call ~addressed
    ~kept:({ locals; constants; names; deprecated_filled; next_label } : kept) =
  let diagnostics = Diagnostics.create () in
  let rec st =
    lazy
      {
        target;
        resolved;
        loaded;
        declarations;
        module_id;
        diagnostics;
        elaborate =
          Elaborate.create target module_id
            (In_function (Resolve.origin resolved))
            ~diagnostics ~bodies
            ~constant:(fun purpose e -> constant (Lazy.force st) purpose e)
            ~name:(fun _ path -> named (Lazy.force st) path)
            ~tag:(fun _ _ path -> named (Lazy.force st) path)
            ~declare:(fun enumerator ->
              declare_enumerator (Lazy.force st) enumerator);
        locals;
        local_types = Symbols.empty;
        constants;
        being_read = Symbols.empty;
        next_label;
        names;
        deprecated_filled;
        casts = Source.Span.Map.empty;
        flow = Flow.create ();
        addressed;
        call =
          (fun ~floating callee args ~at ->
            call (Lazy.force st) ~floating callee args ~at);
      }
  in
  Lazy.force st

let owned_by st owner f =
  let outside = st.elaborate in
  st.elaborate <- Elaborate.owned_by outside owner;
  Fun.protect f ~finally:(fun () -> st.elaborate <- outside)

let aside st owner f =
  let outside = st.elaborate in
  let within = Elaborate.aside outside in
  st.elaborate <- Elaborate.owned_by within owner;
  Fun.protect
    (fun () -> Flow.aside st.flow f)
    ~finally:(fun () ->
      st.elaborate <- outside;
      st.names <-
        List.rev_append (Elaborate.member_declarations within) st.names)

let is_in_functor st =
  match Elaborate.owner st.elaborate with
  | Functor _ -> true
  | In_file _ | Module _ | Module_type | Parameter _ | Application _ -> false

let elaborated st f =
  let result = f st.elaborate in
  Elaborate.finish st.elaborate;
  result

(* Whether the [types] of what is written at [node] have a size. If one has
   none, that is reported once. *)
let have_sizes st node types =
  match List.find_map (without_size st) types with
  | Some diagnostic ->
      report_at st (Ast.span node) diagnostic;
      false
  | None -> true

let type_of_value st node ({ ty; _ } : Ty.slot) : Ty.t =
  if have_sizes st node [ ty ] then Ty.drop_outer_restrict ty else Error

let value_type st written =
  elaborated st (fun t -> Elaborate.operand t written)
  |> type_of_value st written

let result_type st written =
  elaborated st @@ fun t -> Elaborate.result t written

let variable_types st written variables =
  let found =
    elaborated st @@ fun t -> Elaborate.variables t written variables
  in
  let types = List.map (fun (_, ({ ty; _ } : Ty.slot)) -> ty) found in
  if have_sizes st written types then found
  else List.map (fun (v, _) -> (v, Ty.mutable_ Error)) found

let value_type_either st written =
  elaborated st (fun t -> Elaborate.either t written)
  |> type_of_value st written

let bind st token slot =
  let symbol =
    Option.bind token (fun token -> Resolve.definition token st.resolved)
  in
  symbol
  |> Option.iter (fun symbol -> st.locals <- Symbols.add symbol slot st.locals);
  symbol

let set_constant st symbol constant =
  st.constants <- Symbols.add symbol constant st.constants

let define_type st symbol written =
  let set progress =
    st.local_types <- Symbols.add symbol progress st.local_types
  in
  set Being_defined;
  let name = Symbol.name symbol in
  elaborated st @@ fun t -> set (Defined (Elaborate.definition t ~name written))

let new_label st =
  let label = st.next_label in
  st.next_label <- label + 1;
  Typed.Label label

let operator_span node =
  match Ast.operator_span node with
  | Some span -> span
  | None -> failwith "an operator with no token"

let closing_brace body =
  match List.rev (Cst.Node.child_tokens (Ast.syntax body)) with
  | { token = { kind = RBrace; span; _ }; _ } :: _ -> Some span
  | _ -> None

let macro_span macro =
  match Ast.Expr_macro.name macro with
  | Some token -> token.span
  | None -> failwith "a macro with no name"

(* The root has a token if any node has one. *)
let span_within syntax =
  match Cst.Node.span_within syntax with
  | Some span -> span
  | None -> failwith "a file with no token"

let node_span node = span_within (Ast.syntax node)
let expr_span e = span_within (Ast.expr_syntax e)
let typed span kind ty : Typed.expr = { kind; ty; span }
let invalid span = typed span Invalid Error

let reject st e diagnostic =
  report_expr st e diagnostic;
  invalid (expr_span e)

let deprecated_member st name member : Named.deprecated option =
  Interface.Elaborate.deprecated_members (bodies st)
  |> Interface.Deprecated_members.find member
  |> Option.map (fun says -> { Named.name; kind = Member; says })

let fill_member st ~value ~name member =
  deprecated_member st name member
  |> Option.iter (fun member ->
      st.deprecated_filled <- { Named.value; member } :: st.deprecated_filled)

let name_member st (name : Token.t) member =
  let use : Named.name =
    {
      span = name.span;
      referent = Member member;
      site = Uses_here;
      bound_in = None;
      deprecated =
        Token.name name
        |> Option.and_then (fun name -> deprecated_member st name member);
    }
  in
  st.names <- use :: st.names

let note_cast st ~at into = st.casts <- Source.Span.Map.add at into st.casts

let type_of_cast st ~at =
  match Source.Span.Map.find_opt at st.casts with
  | Some into -> into
  | None -> failwith "a cast that was not checked"

type found = {
  structs : Ty.structs;
  diagnostics : Source.Diagnostic.t list;
  locals : Ty.slot Symbols.t;
  constants : Interface.constant Symbols.t;
  names : Named.name list;
  deprecated_filled : Named.deprecated_member_filled list;
}

let values constants =
  Symbols.filter_map
    (fun _ -> function
      | Evaluated constant -> constant | Being_evaluated _ -> None)
    constants

let finish (st : t) =
  {
    structs = structs st;
    diagnostics = Diagnostics.to_list st.diagnostics;
    locals = st.locals;
    constants = values st.constants;
    names =
      List.rev_append (Elaborate.member_declarations st.elaborate) st.names;
    deprecated_filled = st.deprecated_filled;
  }
