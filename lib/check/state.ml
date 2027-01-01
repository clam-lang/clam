module Diagnostic = Source.Diagnostic
module Diagnostics = Source.Diagnostics
module Symbols = Symbol.Map
module Elaborate = Interface.Elaborate

type local_type = Being_defined | Defined of Ty.slot

type t = {
  target : Target.t;
  resolved : Resolve.t;
  declarations : Interface.declarations;
  module_id : Symbol.Module_id.t;
  diagnostics : Diagnostics.t;
  mutable elaborate : Elaborate.t;
  mutable locals : Ty.slot Symbols.t;
  mutable local_types : local_type Symbols.t;
  mutable constants : Interface.constant Symbols.t;
  mutable being_read : (unit -> Integer.typed_value option) Symbols.t;
  mutable next_label : int;
  mutable names : Named.name list;
  flow : Flow.t;
  addressed : Symbol.Set.t;
  call : Constant.call;
}

let report st = Diagnostics.report st.diagnostics
let report_all st = Diagnostics.report_all st.diagnostics
let report_at st = Diagnostics.report_at st.diagnostics
let structs st = Elaborate.structs st.elaborate
let enums st = Elaborate.enums st.elaborate
let incomplete st ty = Elaborate.incomplete st.elaborate ty

let enumerators st ({ id; _ } : Ty.enum) =
  match Ty.Body_id.Map.find_opt id (Elaborate.enums st.elaborate) with
  | Some enumerators -> enumerators
  | None -> failwith "an enum with no body"

let is_type st symbol =
  Symbols.mem symbol st.local_types
  || Option.is_some (st.declarations.type_ symbol)

let top_level st module_ (token : Token.t option) =
  match Option.bind token Token.name with
  | None -> None
  | Some name -> (
      match Modules.find name module_ with
      | Some (Known { symbol; _ }) ->
          st.declarations.value symbol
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
  match Resolve.use path st.resolved with
  | None -> unknown
  | Some symbol -> (
      match
        (Symbols.find_opt symbol st.local_types, st.declarations.type_ symbol)
      with
      | Some (Defined ty), _ | None, Some ty -> ty
      | Some Being_defined, _ -> reported Interface.defined_as_itself
      | None, None -> reported Interface.not_a_type)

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
          st.constants <- Symbols.add symbol constant st.constants)

(* The state has an [Elaborate.t], which calls back to look up a name, and that
   needs the state. So the state is lazy, and is forced once it is there. *)
let create target module_id ~resolved ~declarations ~structs ~enums ~constant
    ~call ~addressed =
  let diagnostics = Diagnostics.create () in
  let rec st =
    lazy
      {
        target;
        resolved;
        declarations;
        module_id;
        diagnostics;
        elaborate =
          Elaborate.create target module_id In_function ~diagnostics ~structs
            ~enums
            ~constant:(fun purpose e -> constant (Lazy.force st) purpose e)
            ~name:(fun _ path -> named (Lazy.force st) path)
            ~tag:(fun _ _ path -> named (Lazy.force st) path)
            ~declare:(fun enumerator ->
              declare_enumerator (Lazy.force st) enumerator);
        locals = Symbols.empty;
        local_types = Symbols.empty;
        constants = Symbols.empty;
        being_read = Symbols.empty;
        next_label = 0;
        names = [];
        flow = Flow.create ();
        addressed;
        call = (fun callee args ~at -> call (Lazy.force st) callee args ~at);
      }
  in
  Lazy.force st

let owned_by st owner f =
  let outside = st.elaborate in
  st.elaborate <- Elaborate.owned_by outside owner;
  Fun.protect f ~finally:(fun () -> st.elaborate <- outside)

let is_in_functor st =
  match Elaborate.owner st.elaborate with
  | Functor _ -> true
  | In_file _ | Module _ | Module_type | Parameter _ | Application _ -> false

let elaborated st f =
  let result = f st.elaborate in
  Elaborate.finish st.elaborate;
  result

let value_type st written =
  let slot = elaborated st @@ fun t -> Elaborate.operand t written in
  Ty.drop_outer_restrict slot.ty

let result_type st written =
  elaborated st @@ fun t -> Elaborate.result t written

let variable_types st written variables =
  elaborated st @@ fun t -> Elaborate.variables t written variables

let value_type_either st written =
  let slot = elaborated st @@ fun t -> Elaborate.either t written in
  Ty.drop_outer_restrict slot.ty

let bind st token slot =
  let symbol =
    Option.bind token (fun token -> Resolve.definition token st.resolved)
  in
  symbol
  |> Option.iter (fun symbol -> st.locals <- Symbols.add symbol slot st.locals);
  symbol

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
  match List.find_map Cst.Node.span (Cst.Node.ancestors syntax) with
  | Some span -> span
  | None -> failwith "a file with no token"

let node_span node = span_within (Ast.syntax node)
let expr_span e = span_within (Ast.expr_syntax e)
let typed span kind ty : Typed.expr = { kind; ty; span }
let invalid span = typed span Invalid Error

let reject st e diagnostic =
  report_expr st e diagnostic;
  invalid (expr_span e)

let name_member st (name : Token.t) member =
  let use : Named.name =
    { span = name.span; referent = Member member; site = Uses_here }
  in
  st.names <- use :: st.names

type found = {
  structs : Ty.structs;
  diagnostics : Source.Diagnostic.t list;
  locals : Ty.slot Symbols.t;
  names : Named.name list;
}

let finish st =
  {
    structs = structs st;
    diagnostics = Diagnostics.to_list st.diagnostics;
    locals = st.locals;
    names =
      List.rev_append (Elaborate.member_declarations st.elaborate) st.names;
  }
