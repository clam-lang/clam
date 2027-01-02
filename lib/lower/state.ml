module Build = Core_build
module Symbols = Symbol.Map
open Lower_type

type values = Interface.value Symbols.t

type shared = {
  value : Symbol.t -> Interface.value option;
  structs : Ty.structs;
  is_assignable : Ty.slot -> bool;
  file : Path.t;
  lines : Source.Lines.t;
  counter : Build.counter;
  symbols : Symbol.Supply.t;  (** for the ones that [new_array] makes *)
  mutable locals : Core.local Symbols.t;
      (** of every function lowered so far, as no two locals share a symbol *)
  mutable used : values;  (** as {!used} gives it *)
  mutable arrays : Core.variable list;  (** the last first *)
  mutable declared_const : Core.local list;
}

type t = { shared : shared; supply : Build.supply }

let create ~symbols ~value ~structs ~is_assignable ~file ~lines =
  {
    symbols;
    value;
    structs;
    is_assignable;
    file;
    lines;
    counter = Build.counter ();
    locals = Symbols.empty;
    used = Symbols.empty;
    arrays = [];
    declared_const = [];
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

let bind_declared_const st symbol slot =
  let local = bind st symbol slot in
  st.shared.declared_const <- local :: st.shared.declared_const;
  local

let declared_const { declared_const; _ } = declared_const

let never_returns (value : Interface.value) =
  match value.kind with
  | Function { returns = Never_returns; _ } -> true
  | Function { returns = Returns; _ } | Variable _ | Constant _ | Expression _
    ->
      false

(* What is in a module that was given a module type is not known before [Mono],
   even if it is C's:

     module type Output { extern int puts(const char* text); }
     module out : Output = other;

   `out::puts` is the `puts` that `other` has, with a header or without, so it
   is a [Native] symbol until then. *)
let global_of symbol (value : Interface.value) : Core.global =
  match (value.linkage, Symbol.owner symbol) with
  | Native, _
  | C_symbol, (Module _ | Parameter _ | Functor { declared = By_module_type; _ })
    ->
      Native symbol
  | ( C_symbol,
      ( In_file _ | Module_type
      | Functor { declared = By_body; _ }
      | Application _ ) ) ->
      C_symbol
        { name = Symbol.name symbol; never_returns = never_returns value }
  | C_header { use = Type _; _ }, _ -> failwith "a value that is a type of C"
  | C_header { use = Value name; _ }, _ -> (
      match value.kind with
      | Function _ -> Header_function name
      | Variable held | Expression { slot = held; gives = Place } ->
          Header_variable { name; slot = slot held }
      | Expression { gives = Value; _ } -> Header_macro name
      | Constant _ -> failwith "a constant has no symbol")

let use_global { shared; _ } symbol =
  match shared.value symbol with
  | None -> failwith "a symbol with no declaration"
  | Some value ->
      shared.used <- Symbols.add symbol value shared.used;
      value

let global st symbol = global_of symbol (use_global st symbol)

let pointer_to_function st symbol : Core.constant =
  let value = use_global st symbol in
  match value.kind with
  | Function { signature = called; _ } ->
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

let new_array { shared; supply } slot value : Core.global =
  let name = string_of_int (Build.fresh supply) in
  let symbol = Symbol.Supply.make shared.symbols name in
  let array : Core.variable =
    { symbol; slot; value; span = Build.span supply; file = shared.file }
  in
  shared.arrays <- array :: shared.arrays;
  Native symbol

let members st = Ty.members st.shared.structs
let is_assignable st = st.shared.is_assignable

let adt_member_slot st id ({ index; _ } : Typed.member) =
  match Ty.member_at st.shared.structs id index with
  | Some member -> slot member.slot
  | None -> failwith "a member that its struct does not have"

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
