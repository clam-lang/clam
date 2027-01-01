open Core
module Body_id = Symbol.Body_id

type t =
  | Adt of adt
  | Incomplete of ty
  | Array of { element : ty; length : int }
  | Slice of slot

(* The types written in a module's code. That of any other part of a value is one
   of these or is inside one. *)

let of_constant : constant -> ty list = function
  | Null ty | Zero ty | Align_of ty -> [ ty ]
  | Bool_value _ | Integer_value _ | Floating_value _ | Function _ | Text _ ->
      []

let of_place ({ root; projections = _ } : place) =
  match root with Local _ -> [] | Global { slot; _ } -> [ slot.ty ]

let of_aggregate (of_part : _ -> ty list) : _ aggregate -> ty list = function
  | Make_struct (ty, values) -> ty :: List.concat_map of_part values
  | Make_union { value; _ } -> of_part value
  | Make_case { payload; _ } -> of_part payload
  | Make_array { values; _ } as array ->
      Core_type.of_aggregate array
      :: List.concat_map of_part (Iarray.to_list values)

let rec of_static : static -> ty list = function
  | Constant constant -> of_constant constant
  | Address_of { root = Variable { slot; _ }; _ } -> [ slot.ty ]
  | Address_of { root = Variable_at pointer; _ } -> of_static pointer
  | Cast (ty, value) -> ty :: of_static value
  | Aggregate aggregate -> of_aggregate of_static aggregate

let of_operand = function
  | Constant constant -> of_constant constant
  | Load place -> of_place place

let of_rvalue = function
  | Address_of place -> of_place place
  | Aggregate aggregate -> of_aggregate of_operand aggregate
  | Use e
  | Bit_not (_, e)
  | Not e
  | Floating_negate (_, e)
  | In_range { value = e; _ }
  | Floating_to_integer { value = e; _ } ->
      of_operand e
  | Cast (ty, e) | Assert_present { ty; pointer = e; _ } -> ty :: of_operand e
  | Check_bound { value = a; limit = b; _ }
  | Arith { lhs = a; rhs = b; _ }
  | Floating_arith { lhs = a; rhs = b; _ }
  | Compare (_, a, b) ->
      of_operand a @ of_operand b

let of_signature { params; result; is_variadic = _ } =
  result :: Iarray.to_list params

let rec of_stmt ({ kind; _ } : stmt) =
  match kind with
  | Declare ({ slot; _ }, value) -> slot.ty :: of_option of_rvalue value
  | Read_volatile ({ slot; _ }, place) -> slot.ty :: of_place place
  | Assign (place, e) -> of_place place @ of_rvalue e
  | Write_volatile (place, e) -> of_place place @ of_operand e
  | Call { result; callee; args } ->
      of_option (fun (local : local) -> [ local.slot.ty ]) result
      @ List.concat_map of_operand (callee :: args)
  | If { condition; then_; else_ } ->
      of_operand condition @ of_stmts then_ @ of_stmts else_
  | Loop { body; _ } | Labeled (_, body) | Block body -> of_stmts body
  | Break _ | Fail _ -> []
  | Switch { value; _ } -> of_operand value
  | Return e -> of_operand e

and of_stmts body = List.concat_map of_stmt body

and of_option : 'a. ('a -> ty list) -> 'a option -> ty list =
 fun f -> Option.fold ~none:[] ~some:f

let of_function { params; result; body; _ } =
  (result :: List.map (fun ({ slot; _ } : local) -> slot.ty) params)
  @ of_stmts body

let of_import = function
  | Import_variable (_, { ty; _ }) -> [ ty ]
  | Import_function (_, signature) -> of_signature signature

let of_variable ({ slot; value; _ } : variable) = slot.ty :: of_static value

let ty_of_member = function
  | Whole { ty; _ } | Bits { slot = { ty; _ }; _ } | Padding { ty; _ } -> ty

let members_of { body; _ } =
  match body with
  | Struct members | Union members ->
      Iarray.to_list members |> List.map ty_of_member
  | Enum_union { tag; payloads } ->
      Integer tag :: (Iarray.to_list payloads |> List.map (fun { ty; _ } -> ty))

let written { adts; imports; variables; functions; file = _; headers = _ } =
  let members =
    Body_id.Map.bindings adts
    |> List.concat_map (fun (id, adt) -> (Adt id : ty) :: members_of adt)
  in
  members
  @ List.concat_map of_import imports
  @ List.concat_map of_variable variables
  @ List.concat_map of_function functions

(* C needs the definition of a type before one that has it by value. What a
   pointer or a slice points to is defined too, but anywhere.

   There are two walks. [by_value] defines a type after its parts, and does not
   follow pointers. [all] starts one for a type that is written in the module,
   and then for what is behind its pointers. For `int[][]`, a slice of slices:

   {v
   all int[][]
     by_value int[][]       defined: clam_slice_slice_int
     all int[]
       by_value int[]       defined: clam_slice_int
       all int              nothing to define
   v}

   The outer one is first, as it has only a pointer to the other in it.

   The members of every struct of the module are written types too, so a pointer
   in a struct needs no other walk. *)

module Types = Map.Make (struct
  type t = ty

  let compare = Stdlib.compare
end)

(* [seen] has a type from when its parts are looked at, and not only once it is
   defined. Two types that only differ in a `restrict` are one here, as they are
   one struct in C. *)
type progress = { seen : unit Types.t; defined : t list  (** the last first *) }

let in_definition_order ?(also = []) ({ adts; _ } as core) =
  let rec by_value progress held =
    let ty = Core_type.drop_outer_restrict held in
    match ty with
    | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _ ->
        progress
    | (Adt _ | Abstract _ | Array _ | Slice _) when Types.mem ty progress.seen
      ->
        progress
    | Adt id -> (
        match Body_id.Map.find_opt id adts with
        | Some adt -> define progress ty (Adt adt) ~parts:(members_of adt)
        | None -> define progress ty (Incomplete ty) ~parts:[])
    | Abstract _ -> define progress ty (Incomplete ty) ~parts:[]
    | Array { element; length } ->
        define progress ty (Array { element; length }) ~parts:[ element ]
    | Slice _ ->
        define progress ty (Slice (Core_type.slice_element ty)) ~parts:[]
  and define progress ty aggregate ~parts =
    let progress = { progress with seen = Types.add ty () progress.seen } in
    let progress = List.fold ~init:progress by_value parts in
    { progress with defined = aggregate :: progress.defined }
  in
  let rec all progress (ty : ty) =
    let progress = by_value progress ty in
    match ty with
    | Integer _ | Floating _ | Bool | Void | Adt _ | Abstract _ -> progress
    | Function_pointer signature ->
        List.fold ~init:progress all (of_signature signature)
    | Pointer { pointee = ty; _ }
    | Array { element = ty; _ }
    | Slice { element = ty; _ } ->
        all progress ty
  in
  let { defined; _ } =
    written core @ also
    |> List.fold ~init:{ seen = Types.empty; defined = [] } all
  in
  List.rev defined

let having_member ty ({ adts; _ } : Core.t) =
  let is_the_type member =
    Stdlib.compare (Core_type.drop_outer_restrict member) ty = 0
  in
  Body_id.Map.bindings adts
  |> List.filter_map (fun (id, adt) ->
      if List.exists is_the_type (members_of adt) then Some id else None)
