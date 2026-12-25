open Ast
module Diagnostic = Source.Diagnostic
module Struct_id = Symbol.Struct_id

type t = {
  target : Target.t;
  module_ : Symbol.Module_id.t;
  origin : Struct_id.origin;
  name : t -> path -> Ty.t;
  mutable waiting : (Struct_id.t * ty_struct) list;
  mutable structs : Ty.structs;
  mutable diagnostics : Diagnostic.t list;  (** the last one first *)
}

let create target module_ origin ~structs ~name =
  { target; module_; origin; name; waiting = []; structs; diagnostics = [] }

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
  | (Integer _ | Bool | Void | Optional _ | Nullptr | Struct _) as inner ->
      rejected t suffix (fun span -> optional_of_other span inner)

(* [name] is for a struct that is the whole of the type. *)
let rec structure t node ~name = function
  | Ty_specifier s -> specifier t ~name s
  | Ty_qualified _ -> not_implemented t node "type qualifiers are"
  | Ty_pointer { pointee; _ } -> Pointer (structure t node ~name:None pointee)
  | Ty_optional { suffix; inner } ->
      optional t suffix (structure t node ~name:None inner)
  | Ty_array { suffix; _ } -> not_implemented t suffix "arrays are"
  | Ty_slice { suffix; _ } -> not_implemented t suffix "slices are"
  | Ty_function { suffix; _ } -> not_implemented t suffix "function types are"

let any t node ~name =
  Type.structure node
  |> Option.fold ~none:Ty.Error ~some:(structure t node ~name)

let result t node = any t node ~name:None
let definition t ~name node = any t node ~name:(Some name)

let not_void t node : Ty.t -> Ty.t = function
  | Void -> not_implemented t node "values of type `void` are"
  | (Integer _ | Bool | Pointer _ | Optional _ | Nullptr | Struct _ | Error) as
    ty ->
      ty

let value t node = result t node |> not_void t node
let value_named t path = t.name t path |> not_void t path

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
