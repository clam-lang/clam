module Build = Core_build
module Symbols = Symbol.Map
open Lower_type

type values = Interface.value Symbols.t

type shared = {
  module_id : Symbol.Module_id.t;
  values : values;
  structs : Ty.structs;
  file : Path.t;
  lines : Source.Lines.t;
  counter : Build.counter;
  mutable next_index : int;  (** of the next symbol that [new_array] makes *)
  mutable locals : Core.local Symbols.t;
      (** of every function lowered so far, as no two locals share a symbol *)
  mutable used : values;  (** as {!used} gives it *)
  mutable arrays : Core.variable list;  (** the last first *)
}

type t = { shared : shared; supply : Build.supply }

let create module_id ~(interface : Interface.t) ~structs ~file ~text ~next_index
    =
  {
    module_id;
    values = interface.values;
    structs;
    file;
    lines = Source.Lines.of_text text;
    counter = Build.counter ();
    next_index;
    locals = Symbols.empty;
    used = Symbols.empty;
    arrays = [];
  }

let used { used; _ } = used
let arrays { arrays; _ } = List.rev arrays
let start shared span = { shared; supply = Build.supply shared.counter span }
let file st = st.shared.file

let position st (span : Source.Span.t) =
  Source.Lines.position st.shared.lines span.start

let within st span = { st with supply = Build.within st.supply span }
let made st kind : Core.stmt = Build.stmt st.supply kind

let bind st symbol slot =
  let local = Build.variable st.supply (Some (Symbol.name symbol)) slot in
  st.shared.locals <- Symbols.add symbol local st.shared.locals;
  local

(* What is in a module that was given a module type is not known before [Mono],
   even if it is C's:

     module type Output { extern int puts(const char* text); }
     module out : Output = other;

   `out::puts` is the `puts` that `other` has, with a header or without, so it
   is a [Native] symbol until then. *)
let global_of symbol (value : Interface.value) : Core.global =
  match (value.linkage, Symbol.owner symbol) with
  | Native, _ | C_symbol, (Module _ | Parameter _ | Functor { path = _ :: _; _ })
    ->
      Native symbol
  | C_symbol, (File | Module_type | Functor { path = []; _ } | Application _) ->
      C_symbol (Symbol.name symbol)
  | C_header { name; params; _ }, _ -> (
      match value.kind with
      | Function _ -> Header_function { name; param_types_in_c = params }
      | Variable held | Expression { slot = held; gives = Place } ->
          Header_variable { name; slot = slot held }
      | Expression { gives = Value; _ } -> Header_macro name
      | Constant _ -> failwith "a constant has no symbol")

let use_global { shared; _ } symbol =
  match Symbols.find_opt symbol shared.values with
  | None -> failwith "a symbol with no declaration"
  | Some value ->
      shared.used <- Symbols.add symbol value shared.used;
      value

let global st symbol = global_of symbol (use_global st symbol)

let pointer_to_function st symbol : Core.constant =
  let value = use_global st symbol in
  match value.kind with
  | Function called ->
      Function { global = global_of symbol value; signature = signature called }
  | Variable _ | Constant _ | Expression _ ->
      failwith "a pointer to what is not a function"

let global_variable st symbol =
  match use_global st symbol with
  | { kind = Variable held; _ } as value -> (global_of symbol value, slot held)
  | { kind = Function _ | Constant _ | Expression _; _ } ->
      failwith "the place of what is not a variable"

let variable_place st symbol : Core.place =
  match Symbols.find_opt symbol st.shared.locals with
  | Some local -> Build.place_of_local local
  | None ->
      let global, slot = global_variable st symbol in
      { root = Global { global; slot }; projections = [] }

(* A symbol that is not in the source. *)
let new_symbol shared name =
  let index = shared.next_index in
  shared.next_index <- index + 1;
  Symbol.make shared.module_id ~index name

let new_array { shared; supply } slot value : Core.global =
  let name = string_of_int (Build.fresh supply) in
  let symbol = new_symbol shared name in
  let array : Core.variable =
    { symbol; slot; value; span = Build.span supply; file = shared.file }
  in
  shared.arrays <- array :: shared.arrays;
  Native symbol

let members st = Ty.members st.shared.structs

let adt_member_slot st id ({ index; _ } : Typed.member) =
  let member : Ty.member =
    List.nth (Ty.all_members st.shared.structs id) index
  in
  slot member.slot

let member_slot st (outer : Core.ty) m =
  match outer with
  | Adt id -> adt_member_slot st id m
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Abstract _ | Array _ | Slice _ ->
      failwith "a member of another type"

let member_projection st outer m : Core.projection =
  Member { member = member m; slot = member_slot st outer m }

let member_place st place m =
  Build.project place [ member_projection st (Core_type.of_place place).ty m ]

let tag_of st (t : Ty.t) =
  match t with
  | Enum_union id -> (
      match Ty.Body_id.Map.find_opt id st.shared.structs with
      | Some (Cases { tag; _ }) -> tag
      | Some (Members _ | Alternatives _) | None ->
          failwith "an enum union with no cases")
  | _ -> failwith "the tag of another type"
