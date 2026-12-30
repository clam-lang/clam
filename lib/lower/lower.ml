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

(* The declaration of a struct, a union or an enum union:

   {v
     type Flags = struct {
         unsigned level : 3;       Bits, of an `unsigned`
         unsigned : 0;             Padding: it is no member
         int count;                Whole
     };
   v} *)
let adt ~number id (body : Ty.body) : Core.adt =
  let member_decl ({ name; slot = held; bits; is_unaligned = _ } : Ty.member) :
      Core.member_decl =
    match (bits, name) with
    | None, _ -> Whole (slot held)
    | Some { width; laid_out_as }, Some _ ->
        Bits { slot = { (slot held) with ty = ty laid_out_as }; width }
    | Some { width; laid_out_as }, None ->
        Padding { ty = ty laid_out_as; width }
  in
  let (body, packing) : Core.body * int option =
    match body with
    | Members { members; packing } ->
        (Struct (List.map member_decl members), packing)
    | Alternatives { members; packing } ->
        (Union (List.map member_decl members), packing)
    | Cases { tag; cases } ->
        let payloads =
          List.map (fun (case : Ty.member) -> slot case.slot) cases
        in
        (Enum_union { tag; payloads }, None)
  in
  { id; number; body; packing }

(* No value has a type of a module type itself, only of a module of it. In the
   same way, none has a type of a functor before that is applied. *)
let has_no_values id =
  match Body_id.owner id with
  | Module_type | Parameter _ | Functor _ -> true
  | File | Module _ | Application _ -> false

let adts structs =
  let structs =
    Body_id.Map.filter (fun id _ -> not (has_no_values id)) structs
  in
  let numbers = Struct_numbers.of_structs structs in
  Body_id.Map.mapi
    (fun id body -> adt ~number:(Struct_numbers.find id numbers) id body)
    structs

let declaration symbol (value : Interface.value) : Core.import =
  let global = global_of symbol value in
  match value.kind with
  | Variable held -> Import_variable (global, slot held)
  | Function called -> Import_function (global, signature called)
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
let realized ({ realized; values; structs; _ } : Interface.t) : Mono.Realized.t
    =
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
  {
    type_of = Symbols.map (fun (slot : Ty.slot) -> ty slot.ty) realized.type_of;
    body_of = realized.body_of;
    global_of = Symbols.map global realized.symbol_of;
    adts = adts structs;
  }

(* The variables come before the functions, so that all the arrays of slices in
   them are there when the variables of the module are put together. What is
   imported is only known at the end, when everything has been lowered. *)
let run ~(interface : Interface.t) ~file ~text
    ({ module_id; next_index; functions; variables; in_functors = _; structs } :
      Typed.t) : Core.t =
  let shared =
    State.create module_id ~interface ~structs ~file ~text ~next_index
  in
  let variables =
    List.map
      (fun (v : Typed.variable) -> variable (start shared v.span) v)
      variables
  in
  let arrays = State.arrays shared in
  let functions =
    List.map (fun (f : Typed.fn) -> function_ (start shared f.span) f) functions
  in
  let used = Symbols.bindings (State.used shared) in
  let imports =
    used
    |> List.filter_map (fun (symbol, value) -> import symbol value)
    |> List.append (List.map import_array arrays)
  in
  let headers = List.filter_map (fun (_, value) -> header value) used in
  {
    file;
    adts = adts structs;
    imports;
    headers;
    variables = arrays @ variables;
    functions;
  }
