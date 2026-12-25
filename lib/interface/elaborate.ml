open Ast
module Diagnostic = Source.Diagnostic
module Struct_id = Symbol.Struct_id

type t = {
  target : Target.t;
  module_ : Symbol.Module_id.t;
  origin : Struct_id.origin;
  name : t -> path -> Ty.t;
  length : expr -> (Z.t, Diagnostic.t list) result;
  mutable waiting : (Struct_id.t * ty_struct) list;
  mutable structs : Ty.structs;
  mutable diagnostics : Diagnostic.t list;  (** the last one first *)
}

let create target module_ origin ~structs ~length ~name =
  {
    target;
    module_;
    origin;
    name;
    length;
    waiting = [];
    structs;
    diagnostics = [];
  }

let structs t = t.structs
let diagnostics t = List.rev t.diagnostics
let report t diagnostic = t.diagnostics <- diagnostic :: t.diagnostics

let rejected t node diagnostic : Ty.t =
  span node |> Option.iter (fun span -> report t (diagnostic span));
  Error

let not_implemented t node what =
  rejected t node (fun span -> Diagnostic.not_implemented span what)

(* Diagnostics *)

let member_twice name span ~earlier =
  Diagnostic.error span ~label:"declared again here"
    ~related:[ (earlier, "first declared here") ]
    (Format.asprintf "the member `%s` is declared twice" name)

let not_a_type span name =
  Diagnostic.error span ~label:"not a type of C's"
    (Format.asprintf "there is no type `%s`" name)

let optional_of_other span ty =
  Diagnostic.error span
    ~label:(Format.asprintf "after `%a`" Ty.pp ty)
    "the type before `?` must be a pointer"

let length_not_positive span =
  Diagnostic.error span ~label:"not greater than zero"
    "an array must have at least one element"

let nothing_to_count span =
  Diagnostic.error span ~label:"no initializer to count"
    "`T[*]` must be the type of a variable that has an initializer"

let contains_itself span =
  Diagnostic.error span ~label:"has the struct in it"
    ~notes:[ "a pointer to it has a fixed size: `T*` or `T*?`" ]
    "a struct must not contain itself"

(* Types *)

(* As in C, the keywords of an integer type can be in any order. *)
let integer t keywords : Integer.t option =
  let count keyword = List.length (List.filter (( = ) keyword) keywords) in
  let rank : Integer.rank option =
    match (count Token.Char, count Short, count Long, count Int) with
    | 1, 0, 0, 0 -> Some Char
    | 0, 1, 0, (0 | 1) -> Some Short
    | 0, 0, 0, (0 | 1) -> Some Int
    | 0, 0, 1, (0 | 1) -> Some Long
    | 0, 0, 2, (0 | 1) -> Some Long_long
    | _ -> None
  in
  match (rank, count Signed, count Unsigned) with
  | Some Char, 0, 0 -> Some (Plain_char t.target.char)
  | Some rank, (0 | 1), 0 -> Some (Ranked (rank, Signed))
  | Some rank, 0, 1 -> Some (Ranked (rank, Unsigned))
  | _ -> None

let is_of_integer : Token.kind -> bool = function
  | Char | Short | Int | Long | Signed | Unsigned -> true
  | _ -> false

let basic t node =
  let keywords =
    Ty_basic.keywords node |> List.map (fun (k : Token.t) -> k.kind)
  in
  let name = keywords |> List.map Token.to_string |> String.concat " " in
  match keywords with
  | [ Bool ] -> Ty.Bool
  | [ Void ] -> Void
  | _ when List.for_all is_of_integer keywords -> (
      match integer t keywords with
      | Some ty -> Integer ty
      | None -> rejected t node (fun span -> not_a_type span name))
  | _ -> not_implemented t node (Format.asprintf "the type `%s` is" name)

let struct_ t ~name node : Ty.t =
  match (Ty_struct.kind node, span node) with
  | Some Struct, Some { start; _ } ->
      let id = Struct_id.make t.module_ t.origin ~start ~name in
      t.waiting <- (id, node) :: t.waiting;
      Struct id
  | Some Union, _ -> not_implemented t node "unions are"
  | None, _ | _, None -> Error

let named t node : Ty.t =
  match (Ty_name.args node, Ty_name.path node) with
  | _ :: _, _ -> not_implemented t node "type arguments are"
  | [], Some path -> t.name t path
  | [], None -> Error

let specifier t ~name = function
  | Spec_basic node -> basic t node
  | Spec_error _ -> Error
  | Spec_name node -> named t node
  | Spec_struct node -> struct_ t ~name node
  | Spec_enum node -> not_implemented t node "enums are"
  | Spec_enum_union node -> not_implemented t node "enum unions are"
  | Spec_tag node -> not_implemented t node "C tags are"
  | Spec_typeof node -> not_implemented t node "`typeof` is"

let optional t suffix : Ty.t -> Ty.t = function
  | Pointer _ as inner -> Optional inner
  | Error -> Error
  | ( Integer _ | Bool | Void | Optional _ | Nullptr | Struct _ | Array _
    | Slice _ ) as inner ->
      rejected t suffix (fun span -> optional_of_other span inner)

let not_void t node : Ty.t -> Ty.t = function
  | Void -> not_implemented t node "values of type `void` are"
  | ( Integer _ | Bool | Pointer _ | Optional _ | Nullptr | Struct _ | Array _
    | Slice _ | Error ) as ty ->
      ty

let rec element_count : Ty.t -> Z.t = function
  | Array { element; length } -> Z.mul (Z.of_int length) (element_count element)
  | Integer _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Struct _
  | Slice _ | Error ->
      Z.one

(* What C compilers accept is a number of bytes, and is larger than this for
   any element. *)
let too_many = Z.shift_left Z.one 40

let array_of t ~at length element : Ty.t =
  let rejected diagnostic : Ty.t =
    at |> Option.iter (fun span -> report t (diagnostic span));
    Error
  in
  if Z.sign length <= 0 then rejected length_not_positive
  else if Z.geq (Z.mul length (element_count element)) too_many then
    rejected (fun span ->
        Diagnostic.not_implemented span "an array of 2^40 or more elements is")
  else Array { element; length = Z.to_int length }

let written_array t e element : Ty.t =
  match t.length e with
  | Ok length -> array_of t ~at:(Cst.Node.span (expr_syntax e)) length element
  | Error diagnostics ->
      List.iter (report t) diagnostics;
      Error

(* [name] is for a struct that is the whole of the type. *)
let rec structure t node ~name = function
  | Ty_specifier s -> specifier t ~name s
  | Ty_qualified _ -> not_implemented t node "type qualifiers are"
  | Ty_pointer { pointee; _ } -> Pointer (structure t node ~name:None pointee)
  | Ty_optional { suffix; inner } ->
      optional t suffix (structure t node ~name:None inner)
  | Ty_array { length = Length length; elem; _ } ->
      written_array t length (element t node elem)
  | Ty_array { suffix; length = Length_inferred; elem } ->
      ignore (element t node elem);
      rejected t suffix nothing_to_count
  | Ty_slice { elem; _ } -> Slice (element t node elem)
  | Ty_function { suffix; _ } -> not_implemented t suffix "function types are"

and element t node written =
  structure t node ~name:None written |> not_void t node

let any t node ~name =
  Type.structure node
  |> Option.fold ~none:Ty.Error ~some:(structure t node ~name)

let result t node = any t node ~name:None
let definition t ~name node = any t node ~name:(Some name)
let value t node = result t node |> not_void t node
let value_named t path = t.name t path |> not_void t path

(* The number of values that an initializer gives an array. *)
let counted_array t suffix initializer_ element : Ty.t =
  match initializer_ with
  | None -> rejected t suffix nothing_to_count
  | Some (Expr_braced braced) ->
      let length = Z.of_int (List.length (Expr_braced.items braced)) in
      array_of t ~at:(span braced) length element
  | Some _ ->
      not_implemented t suffix "counting the elements of this initializer is"

let variable t node =
  match Type.structure node with
  | Some (Ty_array { suffix; length = Length_inferred; elem }) ->
      let element = element t node elem in
      fun ~initializer_ -> counted_array t suffix initializer_ element
  | Some _ | None ->
      let ty = value t node in
      fun ~initializer_:_ -> ty

let either t node =
  let rec structure : either_type -> Ty.t = function
    | Either_name path -> value_named t path
    | Either_array { length = None; _ } -> Error
    | Either_array { length = Some length; elem } ->
        written_array t length (structure elem)
    | Either_function _ -> not_implemented t node "function types are"
  in
  Type_or_expr.as_type node |> Option.fold ~none:Ty.Error ~some:structure

(* Structs *)

type member = { field : Ty.field; span : Source.Span.t }

let member t ty node =
  match (Field.width node, Option.map Token.name (Field.name node)) with
  | Some _, _ ->
      ignore (not_implemented t node "bit-fields are");
      None
  | None, Some (Some name) ->
      span node |> Option.map (fun span -> { field = { name; ty }; span })
  | None, (Some None | None) -> None

let members t = function
  | Member_static_assert node ->
      ignore (not_implemented t node "`static_assert` is");
      []
  | Member_error _ -> []
  | Member_fields node -> (
      List.iter (report t) (Annotation.attributes (Member.attributes node));
      List.iter (report t) (Annotation.alignas (Member.alignas node));
      let ty = Member.ty node |> Option.fold ~none:Ty.Error ~some:(value t) in
      match Member.fields node with
      | [] ->
          ignore (not_implemented t node "anonymous members are");
          []
      | fields -> List.filter_map (member t ty) fields)

let report_repeated t members =
  let check earlier { field = { name; _ }; span } =
    match String.Map.find_opt name earlier with
    | Some first ->
        report t (member_twice name span ~earlier:first);
        earlier
    | None -> String.Map.add name span earlier
  in
  ignore (List.fold ~init:String.Map.empty check members)

(* The type of a member that has the struct in it becomes [Error], so that
   nothing after this meets a value with no end. *)
let without_itself t id { field; span } : Ty.field =
  if Ty.holds_by_value t.structs id field.ty then (
    report t (contains_itself span);
    { field with ty = Error })
  else field

let define t id fields = t.structs <- Struct_id.Map.add id fields t.structs

let rec elaborate_waiting t done_ =
  match t.waiting with
  | [] -> done_
  | (id, node) :: rest ->
      t.waiting <- rest;
      let members = List.concat_map (members t) (Ty_struct.members node) in
      report_repeated t members;
      define t id (List.map (fun member -> member.field) members);
      elaborate_waiting t ((id, members) :: done_)

let finish t =
  elaborate_waiting t [] |> List.rev
  |> List.iter (fun (id, members) ->
      define t id (List.map (without_itself t id) members))
