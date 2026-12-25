include Interface_intf.Types
open Ast
module Elaborate = Elaborate
module Annotation = Annotation
module Diagnostic = Source.Diagnostic

let empty =
  {
    values = Symbol.Map.empty;
    types = Symbol.Map.empty;
    structs = Symbol.Struct_id.Map.empty;
  }

let prelude target =
  let types =
    Prelude.types target
    |> List.map (fun (symbol, ty) -> (symbol, Ty.mutable_ (Integer ty)))
    |> List.to_seq |> Symbol.Map.of_seq
  in
  { empty with types }

let union a b =
  let first _ a _ = Some a in
  {
    values = Symbol.Map.union first a.values b.values;
    types = Symbol.Map.union first a.types b.types;
    structs = Symbol.Struct_id.Map.union first a.structs b.structs;
  }

(* Diagnostics *)

let pp_kind ppf = function
  | Function signature -> Ty.pp_signature ppf signature
  | Variable slot -> Ty.pp_slot ppf slot

let type_differs name span ~earlier =
  Diagnostic.error span
    ~label:(Format.asprintf "declared as `%a` before" pp_kind earlier)
    (Format.asprintf "every declaration of `%s` must give it the same type" name)

let array_in_c span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    ~notes:[ "C passes a pointer to the first element, a `T*`" ]
    "a C function must not take or return an array by value"

let not_a_type span =
  Diagnostic.error span ~label:"not a type" "expected the name of a type"

let defined_as_itself span =
  Diagnostic.error span ~label:"the type being defined"
    "a type must not be defined as itself"

(* Types *)

type definition = { name : string; written : type_ }

(** How far the definition of a type is. *)
type progress = Waiting of definition | Being_defined | Defined of Ty.slot

type types = { module_ : Modules.t; mutable progress : progress Symbol.Map.t }

let set types symbol progress =
  types.progress <- Symbol.Map.add symbol progress types.progress

let define types elaborate symbol { name; written } =
  set types symbol Being_defined;
  let ty = Elaborate.definition elaborate ~name written in
  set types symbol (Defined ty);
  ty

let type_of types elaborate span symbol =
  match Symbol.Map.find_opt symbol types.progress with
  | Some (Defined slot) -> slot
  | Some (Waiting definition) -> define types elaborate symbol definition
  | Some Being_defined ->
      Elaborate.report elaborate (defined_as_itself span);
      Ty.mutable_ Error
  | None -> failwith "a type with no definition"

let named types elaborate path =
  let unknown = Ty.mutable_ Error in
  match (Modules.lookup path types.module_, span path) with
  | Error diagnostic, _ ->
      Elaborate.report elaborate diagnostic;
      unknown
  | Ok (Some { kind = Type; symbol; _ }), Some span ->
      type_of types elaborate span symbol
  | Ok (Some { kind = Function | Variable; _ }), Some span ->
      Elaborate.report elaborate (not_a_type span);
      unknown
  | Ok _, _ -> unknown

(* The module's symbol for a name that a file declares. [None] when the
   declaration has been reported. *)
let declared_symbol module_ (token : Token.t option) =
  match Option.bind token Token.name with
  | None -> None
  | Some name -> (
      match Modules.find name module_ with
      | Some (Known entity) -> Some (entity, name)
      | Some Unknown | None -> None)

(* A type that is defined twice has been reported, and the first counts. *)
let add_definition types decl =
  match
    (declared_symbol types.module_ (Type_def.name decl), Type_def.ty decl)
  with
  | Some ({ symbol; kind = Type; _ }, name), Some written
    when not (Symbol.Map.mem symbol types.progress) ->
      set types symbol (Waiting { name; written })
  | _ -> ()

let define_waiting types elaborate =
  types.progress
  |> Symbol.Map.iter (fun symbol -> function
    | Waiting _ -> (
        (* An earlier one may have needed this one. *)
        match Symbol.Map.find symbol types.progress with
        | Waiting definition ->
            ignore (define types elaborate symbol definition)
        | Being_defined | Defined _ -> ())
    | Being_defined | Defined _ -> ())

let defined types =
  types.progress
  |> Symbol.Map.filter_map (fun _ -> function
    | Defined ty -> Some ty
    | Waiting _ | Being_defined -> None)

(* Functions and variables *)

type state = {
  module_ : Modules.t;
  elaborate : Elaborate.t;
  mutable values : value Symbol.Map.t;
}

let report st diagnostics =
  List.iter (Elaborate.report st.elaborate) diagnostics

(* What stands for two declarations that differ, so that neither the body of the
   function nor its uses are reported for the difference again. *)
let reconcile earlier later =
  match (earlier, later) with
  | Function a, Function b when List.compare_lengths a.params b.params = 0 ->
      let params = List.map2 Ty.reconcile a.params b.params in
      Function { params; result = Ty.reconcile a.result b.result }
  | Variable a, Variable b -> Variable (Ty.reconcile_slots a b)
  | (Function _ | Variable _), _ -> earlier

(* A function and a variable of one name have been reported by [Modules]. *)
let agree a b =
  match (a, b) with
  | Function a, Function b -> Ty.signatures_agree a b
  | Variable a, Variable b -> Ty.slots_agree a b
  | Function _, Variable _ | Variable _, Function _ -> true

let add_symbol st symbol span value =
  let set value = st.values <- Symbol.Map.add symbol value st.values in
  match Symbol.Map.find_opt symbol st.values with
  | None -> set value
  | Some earlier when agree earlier.kind value.kind -> ()
  | Some earlier ->
      report st [ type_differs (Symbol.name symbol) span ~earlier:earlier.kind ];
      set { earlier with kind = reconcile earlier.kind value.kind }

let add st (token : Token.t option) value =
  match (token, declared_symbol st.module_ token) with
  | Some token, Some ({ symbol; _ }, _) -> add_symbol st symbol token.span value
  | _ -> ()

let linkage specifiers =
  let is_extern (token : Token.t) =
    match token.kind with Extern -> true | _ -> false
  in
  if List.exists is_extern specifiers then C_symbol else Native

(* C passes no array by value. *)
let passed_to_c st node : Ty.t -> Ty.t = function
  | Array _ as ty ->
      span node
      |> Option.iter (fun span ->
          Elaborate.report st.elaborate (array_in_c span ty));
      Error
  | ( Integer _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Struct _
    | Slice _ | Error ) as ty ->
      ty

let function_ st decl =
  let elaborated elaborate = Option.fold ~none:Ty.Error ~some:elaborate in
  report st (Annotation.attributes (Fn_decl.attributes decl));
  report st (Annotation.alignas (Fn_decl.alignas decl));
  let linkage = linkage (Fn_decl.specifiers decl) in
  let passed node ty =
    match linkage with C_symbol -> passed_to_c st node ty | Native -> ty
  in
  let param p =
    report st (Annotation.attributes (Param.attributes p));
    let value node =
      (Elaborate.value st.elaborate node).ty |> Ty.copied |> passed node
    in
    elaborated value (Param.ty p)
  in
  let result =
    let result node = Elaborate.result st.elaborate node |> passed node in
    elaborated result (Fn_decl.result decl)
  in
  let params = List.map param (Fn_decl.params decl) in
  add st (Fn_decl.name decl) { kind = Function { params; result }; linkage }

let variables st decl =
  report st (Annotation.attributes (Var_decl.attributes decl));
  report st (Annotation.alignas (Var_decl.alignas decl));
  let linkage = linkage (Var_decl.specifiers decl) in
  let slot =
    match Var_decl.ty decl with
    | Some written -> Elaborate.variable st.elaborate written
    | None -> fun ~initializer_:_ -> Ty.mutable_ Error
  in
  let variable v =
    let slot = slot ~initializer_:(Variable.initializer_ v) in
    add st (Variable.name v) { kind = Variable slot; linkage }
  in
  List.iter variable (Var_decl.variables decl)

(* [Modules] has reported the declarations it does not handle. *)
let declaration st = function
  | Decl_fn decl when List.is_empty (Fn_decl.type_params decl) ->
      function_ st decl
  | Decl_var decl -> variables st decl
  | Decl_attr decl ->
      report st (Annotation.attributes (Attr_decl.attributes decl))
  | Decl_fn _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_module _ | Decl_module_type _ | Decl_error _ ->
      ()

let read target module_ origin ~declared ~included ~length file =
  let known = union declared included in
  let types : types =
    { module_; progress = Symbol.Map.map (fun ty -> Defined ty) known.types }
  in
  let elaborate =
    Elaborate.create target (Modules.id module_) origin ~structs:known.structs
      ~length ~name:(named types)
  in
  let decls = File.decls file in
  decls
  |> List.iter (function
    | Decl_type decl ->
        List.iter
          (Elaborate.report elaborate)
          (Annotation.attributes (Type_def.attributes decl));
        add_definition types decl
    | _ -> ());
  define_waiting types elaborate;
  let st = { module_; elaborate; values = declared.values } in
  List.iter (declaration st) decls;
  Elaborate.finish elaborate;
  ( {
      values = st.values;
      types = defined types;
      structs = Elaborate.structs elaborate;
    },
    Elaborate.diagnostics elaborate )
