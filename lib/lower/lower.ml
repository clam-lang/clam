module Build = Core_build
module Symbols = Symbol.Map
open Lower_type
open State

(* A parameter without a name gets a local too, as the C needs a name for it. *)
let param st ({ symbol; slot = held } : Typed.param) =
  let slot = slot held in
  match symbol with
  | Some symbol -> bind st symbol slot
  | None -> Build.variable st.supply None slot

let function_ st
    ({ symbol; params; result; body; span; closing_brace } : Typed.fn) : Core.fn
    =
  ignore (global st symbol);
  let params = List.map (param st) params in
  let body = Statement.body st body in
  {
    symbol;
    params;
    result = ty result;
    body;
    span;
    closing_brace;
    file = file st;
  }

let variable st ({ symbol; value; span } : Typed.variable) : Core.variable =
  let _, slot = global_variable st symbol in
  {
    symbol;
    slot;
    value = Constant.static st (Core_type.drop_outer_restrict slot.ty) value;
    span;
    file = file st;
  }

module Body_id = Symbol.Body_id

(* The members of a struct, a union or an enum union, and its layout if it is of a
   C header:

   {v
     type Flags = struct {
         unsigned level : 3;       Bits, of an `unsigned`
         unsigned : 0;             Padding: it is no member
         int count;                Whole
     };
   v} *)
let adt_body (body : Ty.body) : Core.body * C_include.layout option =
  let member_decl ({ name; slot = held; bits; is_unaligned = _ } : Ty.member) :
      Core.member_decl =
    match (bits, name) with
    | None, _ -> Whole (slot held)
    | Some { width; laid_out_as }, Some _ ->
        Bits { slot = { (slot held) with ty = ty laid_out_as }; width }
    | Some { width; laid_out_as }, None ->
        Padding { ty = ty laid_out_as; width }
  in
  let (body, layout) : Core.body * C_include.layout option =
    match body with
    | Members { members; layout } ->
        (Struct (Iarray.map member_decl members), layout)
    | Alternatives { members; layout } ->
        (Union (Iarray.map member_decl members), layout)
    | Cases { tag; cases } ->
        let payloads =
          Iarray.map (fun (case : Ty.member) -> slot case.slot) cases
        in
        (Enum_union { tag; payloads }, None)
  in
  (body, layout)

let adt ~number id body : Core.adt =
  let body, layout = adt_body body in
  { id; number; body; layout }

(* No value has a type of a module type itself, only of a module of it. *)
let is_of_module_type id =
  match Body_id.owner id with
  | Module_type -> true
  | In_file _ | Module _ | Parameter _ | Functor _ | Application _ -> false

(* Nor has one a type of a functor before that is applied. *)
let is_of_functor id =
  match Body_id.owner id with
  | Parameter _ | Functor _ -> true
  | Application { application; _ } ->
      Symbol.Application.is_in_functor application
  | In_file _ | Module _ | Module_type -> false

let adts_without left_out structs =
  let structs = Body_id.Map.filter (fun id _ -> not (left_out id)) structs in
  let numbers = Struct_numbers.of_structs structs in
  Body_id.Map.mapi
    (fun id body -> adt ~number:(Struct_numbers.find id numbers) id body)
    structs

let adts_of_module =
  adts_without (fun id -> is_of_module_type id || is_of_functor id)

let declaration symbol (value : Interface.value) : Core.import =
  let global = global_of symbol value in
  match value.kind with
  | Variable held -> Import_variable (global, slot held)
  | Function { signature = called; _ } ->
      Import_function (global, signature called)
  | Constant _ | Expression _ -> failwith "a value that is linked against"

(* What the C of the module has to declare before it is used. What a C header
   declares is not declared again: the header is included. *)
let import symbol (value : Interface.value) =
  match value.linkage with
  | C_header _ -> None
  | Native | C_symbol -> Some (declaration symbol value)

let import_array ({ symbol; slot; _ } : Core.variable) : Core.import =
  Import_variable (Native symbol, slot)

let header (value : Interface.value) =
  match value.linkage with
  | C_header entity -> Some entity
  | Native | C_symbol -> None

(* The types and globals of Core for those of [Interface]. [global] is asked for
   the function or variable that another one stands for, and its declaration
   says whether it is C's. *)
let real_names (values : Interface.value Symbols.t)
    ({ type_of; symbol_of; body_of } : Interface.names) : Mono.Realized.names =
  let global symbol : Mono.Realized.real_global =
    match Symbols.find_opt symbol values with
    | None -> failwith "a symbol with no declaration"
    | Some value -> (
        match global_of symbol value with
        | Native symbol -> Clam_symbol symbol
        | (C_symbol _ | Header_function _ | Header_variable _ | Header_macro _)
          as global ->
            C_global { global; header = header value })
  in
  (* `type Fn = int(int);` is not abstract, so nothing in Core has its name. *)
  let real_type _ (slot : Ty.slot) =
    match slot.ty with Function _ -> None | _ -> Some (Lower_type.slot slot)
  in
  {
    type_of = Symbols.filter_map real_type type_of;
    body_of;
    global_of = Symbols.map global symbol_of;
  }

let rec application values
    ({
       application_id;
       owner;
       arguments;
       argument_of;
       made;
       abstract_types;
       applied_by;
       functor_in;
       functors;
       instance_id = _;
       at = _;
     } :
      Interface.application) : Mono.Realized.application =
  {
    application_id;
    owner;
    applied_by;
    functor_in;
    arguments = real_names values arguments;
    argument_of;
    made;
    abstract_types;
    functors =
      Symbol.Application.Functor_map.map (given_functor values) functors;
  }

and given_functor values
    ({ makes; application = given } : Interface.given_functor) :
    Mono.Realized.given_functor =
  {
    instance_id = given.instance_id;
    makes = real_names values makes;
    application = application values given;
  }

let realized
    ({
       realized =
         { names; argument_of; functors; applications; declare_functors };
       values;
       structs;
       _;
     } :
      Interface.t) : Mono.Realized.t =
  {
    names = real_names values names;
    applications = Symbol.Instance_id.Map.map (application values) applications;
    argument_of;
    functors =
      Symbol.Application.Functor_map.map (given_functor values) functors;
    declare_functors;
    adts = adts_without is_of_module_type structs;
  }

type inherited = {
  functions : Core.fn list;
  used : Interface.value Symbols.t;
      (** as [State.used] gives it, with the types that the `.clmi` knows *)
}

let nothing_inherited = { functions = []; used = Symbols.empty }

type definitions = {
  variables : Typed.variable list;
  functions : Typed.fn list;
  adts : Core.adt Body_id.Map.t;
}
(** What is lowered together: a module, or the body of a functor. *)

(* The variables come before the functions, so that all the arrays of slices in
   them are there when the variables of the module are put together. What is
   imported is only known at the end, when everything has been lowered. *)
let core shared ~file ~inherited { variables; functions; adts } : Core.t =
  let variables =
    List.map
      (fun (v : Typed.variable) -> variable (start shared v.span) v)
      variables
  in
  let arrays = State.arrays shared in
  let functions =
    List.map (fun (f : Typed.fn) -> function_ (start shared f.span) f) functions
  in
  let used =
    Symbols.union
      (fun _ value _ -> Some value)
      (State.used shared) inherited.used
    |> Symbols.bindings
  in
  let imports =
    used
    |> List.filter_map (fun (symbol, value) -> import symbol value)
    |> List.append (List.map import_array arrays)
  in
  let headers = List.filter_map (fun (_, value) -> header value) used in
  {
    file;
    adts;
    declared = Body_id.Map.empty;
    imports;
    headers;
    variables = arrays @ variables;
    functions = inherited.functions @ functions;
  }

let is_assignable_among structs =
  Value_facts.is_assignable (fun id -> Body_id.Map.find_opt id structs)

let value_in ({ values; _ } : Interface.t) symbol =
  Symbols.find_opt symbol values

let with_types ({ abstract; body; whole = _ } : Ty.substitution) =
  Core_map.fn
    {
      abstract = (fun symbol -> slot (abstract symbol));
      body;
      global = Fun.id;
      constant = Fun.id;
    }

let inherited ~symbols ~interface ~real ~file ~text functions : inherited =
  let { structs; _ } : Interface.t = interface in
  let shared =
    State.create ~symbols ~value:(value_in interface) ~structs
      ~is_assignable:(is_assignable_among structs)
      ~file
      ~lines:(Source.Lines.of_text text)
  in
  let function_ (fn : Typed.fn) =
    function_ (start shared fn.span) fn |> with_types real
  in
  let functions = List.map function_ functions in
  { functions; used = State.used shared }

let run ~symbols ~(interface : Interface.t) ~file ~text ~inherited
    ({ functions; variables; structs; _ } : Typed.t) =
  let lines = Source.Lines.of_text text in
  let is_assignable = is_assignable_among structs in
  let shared =
    State.create ~symbols ~value:(value_in interface) ~structs ~is_assignable
      ~file ~lines
  in
  let declared_here symbol _ = Symbols.find symbol interface.values in
  let inherited : inherited =
    { inherited with used = Symbols.mapi declared_here inherited.used }
  in
  core shared ~file ~inherited
    { variables; functions; adts = adts_of_module structs }

(* The file knows the structs of every module that has been read. The body has
   only those that it uses, as this is done for each functor. *)
let functors ~symbols ~interface ~file ~text
    ({ structs; functors; _ } : Typed.t) =
  let lines = Source.Lines.of_text text in
  let adts = adts_without is_of_module_type structs in
  let is_assignable = is_assignable_among structs in
  let body ({ variables; functions; _ } : Typed.functor_) =
    let shared =
      State.create ~symbols ~value:(value_in interface) ~structs ~is_assignable
        ~file ~lines
    in
    let body =
      core shared ~file ~inherited:nothing_inherited
        { variables; functions; adts }
    in
    { body with adts = Aggregates.used_in_core body }
  in
  functors
  |> List.map (fun (functor_ : Typed.functor_) ->
      (functor_.functor_id, lazy (body functor_)))

type alone = { fn : Core.fn; declared_const : Core.local list }

let function_alone ~symbols ~value ~structs ~is_assignable ~file ~lines
    (fn : Typed.fn) =
  let shared =
    State.create ~symbols ~value ~structs ~is_assignable ~file ~lines
  in
  let fn = function_ (start shared fn.span) fn in
  { fn; declared_const = State.declared_const shared }

let body_alone held =
  let body, _layout = adt_body held in
  body
