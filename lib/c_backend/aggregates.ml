open Core
module Body_id = Symbol.Body_id

type t =
  | Adt of adt
  | Incomplete of ty
  | Array of { element : ty; length : int }
  | Slice of ty

(* The types written in a module's code. That of any other part of an
   expression is one of these or is inside one. *)

let of_address { path; global = _ } =
  List.filter_map
    (function As ty -> Some (Pointer ty) | To_member _ | To_element _ -> None)
    path

let rec of_constant : constant -> ty list = function
  | Null ty | Text { ty; _ } -> [ ty ]
  | Address address -> of_address address
  | Union_value { value; _ } -> of_constant value
  | Case_value { payload; _ } -> of_constant payload
  | Bool_value _ | Integer_value _ | Floating_value _ | Zero_value | Function _
    ->
      []
  | Struct_value values | Array_value values ->
      List.concat_map of_constant values
  | Slice_value { element; elements; _ } ->
      Slice element
      ::
      (match elements with
      | Unnamed values -> List.concat_map of_constant values
      | Starting_at address -> of_address address
      | Text_units _ -> [])

let rec of_expr : expr -> ty list = function
  | Constant constant -> of_constant constant
  | Load place | Address_of place -> of_place place
  | Member_of { value = e; _ }
  | Bit_not (_, e)
  | Not e
  | Slice_pointer e
  | Slice_length e
  | Floating_negate e
  | In_range { value = e; _ }
  | Floating_to_integer { value = e; _ } ->
      of_expr e
  | Cast (ty, e) | Assert_present { ty; pointer = e; _ } -> ty :: of_expr e
  | Make_struct (_, values) -> List.concat_map of_expr values
  | Make_union { value; _ } -> of_expr value
  | Make_case { payload; _ } -> of_expr payload
  | Make_array { element; values } ->
      Array { element; length = List.length values }
      :: List.concat_map of_expr values
  | Zero ty -> [ ty ]
  | Make_slice { element; pointer; length } ->
      Slice element :: (of_expr pointer @ of_expr length)
  | Pointer_to_nothing element -> [ element ]
  | Check_position { value = a; limit = b; _ }
  | Arith { lhs = a; rhs = b; _ }
  | Floating_arith { lhs = a; rhs = b; _ }
  | Compare (_, a, b) ->
      of_expr a @ of_expr b
  | Select { condition; then_; else_ } ->
      List.concat_map of_expr [ condition; then_; else_ ]

and of_place : place -> ty list = function
  | Local _ | Global _ -> []
  | Deref e -> of_expr e
  | Member { place; _ } | Tag { place; _ } | Payload { place; _ } ->
      of_place place
  | Element (place, index) -> of_place place @ of_expr index
  | Pointed_element (pointer, index) -> of_expr pointer @ of_expr index

let of_signature { params; result; is_variadic = _ } = result :: params

let of_callee = function
  | Direct _ | Header_expression _ -> []
  | Through pointer -> of_expr pointer

let rec of_stmt = function
  | Declare ({ ty; _ }, value) -> ty :: of_option of_expr value
  | Read_volatile ({ ty; _ }, place) -> ty :: of_place place
  | Assign (place, e) | Write_volatile (place, e) -> of_place place @ of_expr e
  | Call { result; callee; args } ->
      of_option (fun (local : local) -> [ local.ty ]) result
      @ of_callee callee
      @ List.concat_map of_expr args
  | Discard e -> of_expr e
  | If { condition; then_; else_ } ->
      of_expr condition @ of_stmts then_ @ of_stmts else_
  | Loop { body; _ } | Labeled (_, body) | Block body -> of_stmts body
  | Break _ | Fail _ -> []
  | Switch { value; _ } -> of_expr value
  | Return e -> of_expr e

and of_stmts body = List.concat_map of_stmt body

and of_option : 'a. ('a -> ty list) -> 'a option -> ty list =
 fun f -> Option.fold ~none:[] ~some:f

let of_function { params; result; body; _ } =
  (result :: List.map (fun (param : local) -> param.ty) params) @ of_stmts body

let of_import = function
  | Import_variable (_, ty) -> [ ty ]
  | Import_function (_, signature) -> of_signature signature
  | Import_header types -> types

let of_variable ({ ty; value; _ } : variable) = ty :: of_constant value
let ty_of_field = function Whole ty | Bits { ty; _ } | Padding { ty; _ } -> ty

let members_of { body; _ } =
  match body with
  | Struct members | Union members -> List.map ty_of_field members
  | Enum_union { tag; payloads } -> Integer tag :: payloads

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
   pointer or a slice points to is defined too, but anywhere. *)

module Types = Map.Make (struct
  type t = ty

  let compare = Stdlib.compare
end)

type progress = { seen : unit Types.t; defined : t list  (** the last first *) }

let used ({ adts; _ } as core) =
  let rec by_value progress (ty : ty) =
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
    | Slice element -> define progress ty (Slice element) ~parts:[]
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
    | Pointer inside | Array { element = inside; _ } | Slice inside ->
        all progress inside
  in
  let { defined; _ } =
    written core |> List.fold ~init:{ seen = Types.empty; defined = [] } all
  in
  List.rev defined
