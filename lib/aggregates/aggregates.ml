open Core
module Body_id = Symbol.Body_id

type t =
  | Adt of adt
  | Declared of declaration
  | Incomplete of ty
  | Array of { element : ty; length : int }
  | Slice of slot
  | Aligned of slot

type used = Type of t | Global of global | Called of global

(* A type in a module's code is [Sized] if C has to know its size there, and
   [Named] if only a pointer to it can be made of it. That of any other part of a
   value is one of these or is inside one. *)
type use =
  | Sized of ty
  | Place of slot  (** a variable, whose type is [Sized] *)
  | Named of ty
  | Of_global of import
  | Of_called of import  (** a function that is called by its name *)

let of_constant : constant -> use list = function
  | Null ty -> [ Named ty ]
  | Zero ty -> [ Sized ty ]
  | Align_of slot -> [ Place slot ]
  | Function { global; signature = { params; result; _ } as signature } ->
      Of_global (Import_function (global, signature))
      :: List.map (fun ty -> Named ty) (result :: Iarray.to_list params)
  | Bool_value _ | Integer_value _ | Floating_value _ | Text _ -> []

(* What a step goes through: the struct that has the member, or the element that
   others are before. *)
let of_step (from : slot) = function
  | Deref -> Named from.ty
  | Member _ | Tag _ | Element _ -> Sized from.ty
  | Deref_element _ -> Sized (Core_type.pointee from.ty).ty

let of_steps from projections =
  let _, uses =
    List.fold ~init:(from, [ Named from.ty ])
      (fun (from, uses) step ->
        (Core_type.of_projection from step, of_step from step :: uses))
      projections
  in
  uses

let of_address ({ root; projections } : place) =
  let steps = of_steps (Core_type.of_root root) projections in
  match root with
  | Local _ -> steps
  | Global { global; slot } ->
      Of_global (Import_variable (global, slot)) :: steps

(* Of a place that is read or written. *)
let of_place place = Sized (Core_type.of_place place).ty :: of_address place

let of_aggregate (of_part : _ -> use list) : _ aggregate -> use list = function
  | Make_struct (ty, values) -> Sized ty :: List.concat_map of_part values
  | Make_union { id; value; _ } -> Sized (Adt id) :: of_part value
  | Make_case { id; payload; _ } -> Sized (Adt id) :: of_part payload
  | Make_array { values; _ } as array ->
      Sized (Core_type.of_aggregate array)
      :: List.concat_map of_part (Iarray.to_list values)

let rec of_static : static -> use list = function
  | Constant constant -> of_constant constant
  | Address_of { root = Variable { global; slot }; projections; slot = pointee }
    ->
      Named (Core_type.pointer_to pointee)
      :: Of_global (Import_variable (global, slot))
      :: of_steps slot projections
  | Address_of { root = Variable_at pointer; projections; slot = pointee } ->
      (Named (Core_type.pointer_to pointee) :: of_static pointer)
      @ of_steps (Core_type.pointee (Core_type.of_static pointer)) projections
  | Cast (ty, value) -> Named ty :: of_static value
  | Aggregate aggregate -> of_aggregate of_static aggregate

let of_operand = function
  | Constant constant -> of_constant constant
  | Load place -> of_place place

let of_rvalue = function
  | Address_of { place; slot } ->
      Named (Core_type.pointer_to slot) :: of_address place
  | Aggregate aggregate -> of_aggregate of_operand aggregate
  | Use e
  | Bit_not (_, e)
  | Not e
  | Floating_negate (_, e)
  | In_range { value = e; _ }
  | Floating_to_integer { value = e; _ } ->
      of_operand e
  | Cast (ty, e) | Assert_present { ty; pointer = e; _ } ->
      Named ty :: of_operand e
  | Check_bound { value = a; limit = b; _ }
  | Arith { lhs = a; rhs = b; _ }
  | Floating_arith { lhs = a; rhs = b; _ }
  | Compare (_, a, b) ->
      of_operand a @ of_operand b

let of_local ({ slot; _ } : local) = Place slot

let rec of_stmt ({ kind; _ } : stmt) =
  match kind with
  | Declare (local, value) -> of_local local :: of_option of_rvalue value
  | Read_volatile (local, place) -> of_local local :: of_place place
  | Assign (place, e) -> of_place place @ of_rvalue e
  | Write_volatile (place, e) -> of_place place @ of_operand e
  | Call { result; callee; args } ->
      let of_callee =
        match callee with
        | Constant (Function { global; signature }) ->
            [ Of_called (Import_function (global, signature)) ]
        | Constant _ | Load _ -> of_operand callee
      in
      let { params; result = given; is_variadic = _ } =
        Core_type.signature (Core_type.of_operand callee)
      in
      List.map (fun ty -> Sized ty) (given :: Iarray.to_list params)
      @ of_option (fun local -> [ of_local local ]) result
      @ of_callee
      @ List.concat_map of_operand args
  | If { condition; then_; else_ } ->
      of_operand condition @ of_stmts then_ @ of_stmts else_
  | Loop { body; _ } | Labeled (_, body) | Block body -> of_stmts body
  | Break _ | Fail _ -> []
  | Switch { value; _ } -> of_operand value
  | Return e -> of_operand e

and of_stmts body = List.concat_map of_stmt body

and of_option : 'a. ('a -> use list) -> 'a option -> use list =
 fun f -> Option.fold ~none:[] ~some:f

let of_function { params; result; body; _ } =
  (Sized result :: List.map of_local params) @ of_stmts body

(* A function that is called, or a variable that is read, has its types from
   there. *)
let of_import = function
  | Import_variable (_, { ty; alignment = Own; _ }) -> [ Named ty ]
  | Import_variable (_, ({ alignment = Less _ | More _; _ } as slot)) ->
      [ Place slot ]
  | Import_function (_, { params; result; is_variadic = _ }) ->
      List.map (fun ty -> Named ty) (result :: Iarray.to_list params)

let of_variable ({ slot; value; _ } : variable) = Place slot :: of_static value

let slot_of_member = function
  | Whole slot | Bits { slot; _ } -> slot
  | Padding { ty; _ } -> Core_type.unqualified ty

let members_of { body; _ } =
  match body with
  | Struct members | Union members ->
      Iarray.to_list members |> List.map slot_of_member
  | Enum_union { tag; payloads } ->
      Core_type.unqualified (Integer tag) :: Iarray.to_list payloads

let uses
    {
      imports;
      variables;
      functions;
      adts = _;
      declared = _;
      file = _;
      headers = _;
    } =
  List.concat_map of_import imports
  @ List.concat_map of_variable variables
  @ List.concat_map of_function functions

(* C needs the definition of a type before one that has it by value, and before
   any code that uses its size. For what is behind a pointer it needs a name.

   So there are two walks. [define] defines a type after its parts. [name] stops
   at the first struct, whose members nobody asks for. For a function that has a
   variable of the type `Path`, with

     type Path = struct { Line[2] lines; Path*? next; Point[]* marks; };

   they go like this:

   {v
   define Path
     define Line[2]
       define Line          defined: Line, and then Line[2]
     name Path              it is on the way
     name Point[]           declared: clam_slice_struct_Point
                            defined: Path
   v} *)

module Types = Map.Make (struct
  type t = ty

  let compare = Core_type.compare
end)

(* A type and an alignment, for the typedef with both. *)
module Aligned_types = Set.Make (struct
  type t = ty * Qualifier.alignment

  let compare (a, a_alignment) (b, b_alignment) =
    Order.lexicographic
      [
        (fun () -> Core_type.compare a b);
        (fun () -> Stdlib.compare a_alignment b_alignment);
      ]
end)

(* [whole] has a type from when its parts are looked at, and not only once it is
   defined. Two types that only differ in a `restrict` are one here, as they are
   one struct in C. *)
type progress = {
  whole : unit Types.t;
  aligned : Aligned_types.t;
  defined : t list;  (** the last one first *)
  named : t Types.t;
  named_last : ty list;  (** those in [named] that {!define_named} has to see *)
}

type definitions = {
  find : Body_id.t -> adt option;
  declaration : Body_id.t -> declaration option;
  is_whole_behind_pointers : Body_id.t -> bool;
}

type behind_pointers = Named_only | Defined

let walk uses { find; declaration; is_whole_behind_pointers } ~behind_pointers =
  let add_name progress ty aggregate =
    if Types.mem ty progress.named then progress
    else
      {
        progress with
        named = Types.add ty (aggregate ()) progress.named;
        named_last = ty :: progress.named_last;
      }
  in
  let declared id () =
    match declaration id with
    | Some declaration -> Declared declaration
    | None -> Incomplete (Adt id)
  in
  let rec name progress held =
    let ty = Core_type.drop_outer_restrict held in
    match ty with
    | Integer _ | Floating _ | Bool | Void -> progress
    (* C has no array of a type whose size is not known, also behind a
       pointer. *)
    | Pointer { pointee = Array { element; _ } as array; _ } ->
        let progress =
          match behind_pointers with
          | Named_only -> progress
          | Defined ->
              let array = Core_type.drop_outer_restrict array in
              add_name progress array (fun () -> Incomplete array)
        in
        define progress element |> aligned (Core_type.pointee ty)
    | Pointer { alignment = Less _ | More _; _ } ->
        define_place progress (Core_type.pointee ty)
    | Pointer { pointee; _ } -> name progress pointee
    | Function_pointer { params; result; is_variadic = _ } ->
        List.fold ~init:progress name (result :: Iarray.to_list params)
    | Adt id -> add_name progress ty (declared id)
    | Abstract _ | Array _ | Slice _ ->
        add_name progress ty (fun () -> Incomplete ty)
  and define progress held =
    let ty = Core_type.drop_outer_restrict held in
    match ty with
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _ ->
        name progress ty
    | (Adt _ | Abstract _ | Array _ | Slice _) when Types.mem ty progress.whole
      ->
        progress
    | Adt id -> (
        match find id with
        | Some adt -> after progress ty (Adt adt) ~parts:(members_of adt)
        | None -> name progress ty)
    | Abstract _ -> name progress ty
    | Array { element; length } ->
        after progress ty
          (Array { element; length })
          ~parts:[ Core_type.unqualified element ]
    | Slice _ ->
        let element = Core_type.slice_element ty in
        after progress ty (Slice element)
          ~parts:[ Core_type.unqualified (Core_type.pointer_to element) ]
  and after progress ty aggregate ~parts =
    let progress = { progress with whole = Types.add ty () progress.whole } in
    let progress = List.fold ~init:progress define_place parts in
    { progress with defined = aggregate :: progress.defined }
  and define_place progress slot = define progress slot.ty |> aligned slot
  and aligned slot progress =
    let ty = Core_type.drop_outer_restrict slot.ty in
    match slot.alignment with
    | Own -> progress
    | (Less _ | More _)
      when Aligned_types.mem (ty, slot.alignment) progress.aligned ->
        progress
    | Less _ | More _ ->
        let place =
          { (Core_type.unqualified ty) with alignment = slot.alignment }
        in
        {
          progress with
          aligned = Aligned_types.add (ty, slot.alignment) progress.aligned;
          defined = Aligned place :: progress.defined;
        }
  in
  let add progress = function
    | Sized ty -> define progress ty
    | Place slot -> define_place progress slot
    | Named ty -> name progress ty
    (* The C asserts the type of the address of a variable of a header. *)
    | Of_global (Import_variable (_, slot)) ->
        name progress (Core_type.pointer_to slot)
    | Of_global (Import_function _) | Of_called _ -> progress
  in
  (* What is behind the pointers of these can lead to more. *)
  let rec define_named ({ named_last; _ } as progress) =
    match List.sort Core_type.compare named_last with
    | [] -> progress
    | named ->
        let define progress ty =
          match (ty : ty) with
          | Adt id when not (is_whole_behind_pointers id) -> progress
          | Adt _ | Abstract _ | Array _ | Slice _ | Integer _ | Floating _
          | Bool | Void | Pointer _ | Function_pointer _ ->
              define progress ty
        in
        List.fold ~init:{ progress with named_last = [] } define named
        |> define_named
  in
  let progress =
    List.fold
      ~init:
        {
          whole = Types.empty;
          aligned = Aligned_types.empty;
          defined = [];
          named = Types.empty;
          named_last = [];
        }
      add uses
  in
  let { defined; whole; named; _ } =
    match behind_pointers with
    | Named_only -> progress
    | Defined -> define_named progress
  in
  let only_named =
    Types.filter (fun ty _ -> not (Types.mem ty whole)) named |> Types.bindings
  in
  List.map (fun (_, aggregate) -> aggregate) only_named @ List.rev defined

let definitions_in ({ adts; declared; _ } : Core.t) =
  let find id = Body_id.Map.find_opt id adts in
  {
    find;
    declaration =
      (fun id ->
        match find id with
        | Some adt -> Some (Core_type.declaration_of adt)
        | None -> Body_id.Map.find_opt id declared);
    is_whole_behind_pointers = Fun.const true;
  }

let in_definition_order core =
  walk (uses core) (definitions_in core) ~behind_pointers:Named_only

let also_uses types = List.map (fun ty -> Sized ty) types

let with_what_is_behind_pointers ?(also = []) core =
  walk
    (uses core @ also_uses also)
    (definitions_in core) ~behind_pointers:Defined

type needed = { adts : adt Body_id.Map.t; declared : declaration Body_id.Map.t }

let needed uses definitions : needed =
  let add ({ adts; declared } as needed : needed) = function
    | (Adt ({ id; _ } as adt) : t) ->
        { needed with adts = Body_id.Map.add id adt adts }
    | Declared ({ id; _ } as declaration) ->
        { needed with declared = Body_id.Map.add id declaration declared }
    | Incomplete _ | Array _ | Slice _ | Aligned _ -> needed
  in
  walk uses definitions ~behind_pointers:Defined
  |> List.fold
       ~init:{ adts = Body_id.Map.empty; declared = Body_id.Map.empty }
       add

let needed_in_core definitions core = needed (uses core) definitions

let used_in_core core =
  let ({ adts; declared = _ } : needed) =
    needed_in_core (definitions_in core) core
  in
  adts

let needed_in_types definitions types = needed (also_uses types) definitions

module Imports = Set.Make (struct
  type t = import

  let compare = Core_type.compare_imports
end)

let used_of_headers core =
  let of_header = function
    | Sized _ | Place _ | Named _ -> None
    | (Of_global import | Of_called import) as use -> (
        match (Core_type.imported import, use) with
        | (Header_variable _ | Header_macro _), _ -> Some import
        | Header_function _, Of_global _ -> Some import
        | (Header_function _ | Native _ | C_symbol _), _ -> None)
  in
  match core.headers with
  | [] -> []
  | _ :: _ ->
      uses core |> List.filter_map of_header |> Imports.of_list
      |> Imports.elements

let first_use is_wanted core =
  let definitions = definitions_in core in
  let is_used uses =
    List.exists
      (function
        | Of_global import -> is_wanted (Global (Core_type.imported import))
        | Of_called import -> is_wanted (Called (Core_type.imported import))
        | Sized _ | Place _ | Named _ -> false)
      uses
    || walk uses definitions ~behind_pointers:Named_only
       |> List.exists (fun aggregate -> is_wanted (Type aggregate))
  in
  (* A statement with others in it is the place only if none of those is. *)
  let rec in_stmts stmts = List.find_map in_stmt stmts
  and in_stmt ({ kind; span } as stmt) =
    if not (is_used (of_stmt stmt)) then None
    else
      let inside =
        match kind with
        | If { condition; then_; else_ } ->
            if is_used (of_operand condition) then None
            else in_stmts (then_ @ else_)
        | Loop { body; _ } | Labeled (_, body) | Block body -> in_stmts body
        | Declare _ | Read_volatile _ | Assign _ | Write_volatile _ | Call _
        | Break _ | Fail _ | Switch _ | Return _ ->
            None
      in
      Some (Option.value inside ~default:span)
  in
  let in_variable ({ file; span; _ } as variable : variable) =
    if is_used (of_variable variable) then Some (file, span) else None
  in
  let in_function ({ file; span; params; result; body; _ } : fn) =
    if is_used (Sized result :: List.map of_local params) then Some (file, span)
    else in_stmts body |> Option.map (fun span -> (file, span))
  in
  match List.find_map in_variable core.variables with
  | Some _ as found -> found
  | None -> List.find_map in_function core.functions

let having_member ty ({ adts; _ } : Core.t) =
  let is_the_type (member : slot) =
    Core_type.equal (Core_type.drop_outer_restrict member.ty) ty
  in
  Body_id.Map.bindings adts
  |> List.filter_map (fun (id, adt) ->
      if List.exists is_the_type (members_of adt) then Some id else None)
