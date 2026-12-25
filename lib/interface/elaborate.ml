open Ast
module Diagnostic = Source.Diagnostic
module Struct_id = Symbol.Struct_id

type t = {
  target : Target.t;
  module_ : Symbol.Module_id.t;
  origin : Struct_id.origin;
  name : t -> path -> Ty.slot;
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

let const_before_optional span =
  Diagnostic.error span
    ~notes:[ "a `const` optional pointer is written `T*? const`" ]
    ~label:"after a `const` pointer"
    "`const` must come after the `?` of an optional pointer"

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

let function_as_value ty span =
  Diagnostic.error span ~label:"the type of a function"
    ~notes:[ Format.asprintf "a pointer to the function is `%a*`" Ty.pp ty ]
    "a function type must be used behind a pointer"

let const_function span =
  Diagnostic.error span ~label:"of the type of a function"
    ~notes:[ "a `const` pointer to a function is written `R(P)* const`" ]
    "a function type must not be `const`"

let incomplete_in_c name span =
  Diagnostic.error span
    ~label:(Format.asprintf "`%s` has no size here" name)
    ~notes:
      [
        Format.asprintf
          "its header does not say what is in it, or uses something that is \
           not implemented yet: it is used behind a pointer, `%s*`"
          name;
      ]
    "this C type must be used behind a pointer"

let incomplete_in_module module_ name span =
  Diagnostic.error span
    ~label:(Format.asprintf "`%s` is abstract" name)
    ~notes:
      [
        Format.asprintf
          "only `%s.c6` knows what it is: elsewhere it is used behind a \
           pointer, `%s*`"
          (Symbol.Module_id.name module_)
          name;
      ]
    "an abstract type has no size outside the module that defines it"

let incomplete symbol =
  let module_ = Symbol.module_ symbol and name = Symbol.name symbol in
  if Symbol.Module_id.equal module_ Symbol.Module_id.c then incomplete_in_c name
  else incomplete_in_module module_ name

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
  | [ Float ] -> Floating Float
  | [ Double ] -> Floating Double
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

let named t node =
  match (Ty_name.args node, Ty_name.path node) with
  | _ :: _, _ -> Ty.mutable_ (not_implemented t node "type arguments are")
  | [], Some path -> t.name t path
  | [], None -> Ty.mutable_ Error

let specifier t ~name = function
  | Spec_name node -> named t node
  | Spec_basic node -> Ty.mutable_ (basic t node)
  | Spec_error _ -> Ty.mutable_ Error
  | Spec_struct node -> Ty.mutable_ (struct_ t ~name node)
  | Spec_enum node -> Ty.mutable_ (not_implemented t node "enums are")
  | Spec_enum_union node ->
      Ty.mutable_ (not_implemented t node "enum unions are")
  | Spec_tag node -> Ty.mutable_ (not_implemented t node "C tags are")
  | Spec_typeof node -> Ty.mutable_ (not_implemented t node "`typeof` is")

let optional t suffix ({ ty; constness } : Ty.slot) : Ty.t =
  match (ty, constness) with
  | Pointer _, Const -> rejected t suffix const_before_optional
  | Pointer _, Mutable -> Optional ty
  | Error, _ -> Error
  | ( (( Integer _ | Floating _ | Bool | Void | Optional _ | Nullptr
       | Function _ | Struct _ | Abstract _ | Array _ | Slice _ ) as inner),
      _ ) ->
      rejected t suffix (fun span -> optional_of_other span inner)

let not_function t node (slot : Ty.slot) =
  match slot.ty with
  | Function _ as ty -> Ty.mutable_ (rejected t node (function_as_value ty))
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Struct _ | Abstract _ | Array _ | Slice _ | Error ->
      slot

(* The type of a value, though its size need not be known. *)
let object_ t node (slot : Ty.slot) =
  match slot.ty with
  | Void -> Ty.mutable_ (not_implemented t node "values of type `void` are")
  | Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
  | Function _ | Struct _ | Abstract _ | Array _ | Slice _ | Error ->
      not_function t node slot

let complete t node (slot : Ty.slot) =
  match slot.ty with
  | Abstract symbol -> Ty.mutable_ (rejected t node (incomplete symbol))
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Struct _ | Array _ | Slice _ | Error ->
      object_ t node slot

(* The `const` among the qualifiers written at one level of a type. *)
let constness t node qualifiers : Ty.constness =
  let others =
    List.filter (fun (token : Token.t) -> token.kind <> Const) qualifiers
  in
  others
  |> List.iter (fun token ->
      ignore
        (not_implemented t node
           (Format.asprintf "the qualifier `%s` is" (text token))));
  if List.compare_lengths others qualifiers = 0 then Mutable else Const

let rec element_count : Ty.t -> Z.t = function
  | Array { element; length } ->
      Z.mul (Z.of_int length) (element_count element.ty)
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Struct _ | Abstract _ | Slice _ | Error ->
      Z.one

(* What C compilers accept is a number of bytes, and is larger than this for
   any element. *)
let too_many = Z.shift_left Z.one 40

let array_of t ~at length (element : Ty.slot) =
  let rejected diagnostic =
    at |> Option.iter (fun span -> report t (diagnostic span));
    Ty.mutable_ Error
  in
  if Z.sign length <= 0 then rejected length_not_positive
  else if Z.geq (Z.mul length (element_count element.ty)) too_many then
    rejected (fun span ->
        Diagnostic.not_implemented span "an array of 2^40 or more elements is")
  else Ty.array element (Z.to_int length)

let written_array t e element =
  match t.length e with
  | Ok length -> array_of t ~at:(Cst.Node.span (expr_syntax e)) length element
  | Error diagnostics ->
      List.iter (report t) diagnostics;
      Ty.mutable_ Error

let qualified t node (constness : Ty.constness) (slot : Ty.slot) =
  match (constness, slot.ty) with
  | Const, Function _ -> Ty.mutable_ (rejected t node const_function)
  | (Const | Mutable), _ -> Ty.qualify constness slot

(* [name] is for a struct that is the whole of the type. *)
let rec structure t node ~name = function
  | Ty_specifier s -> specifier t ~name s
  | Ty_qualified { qualifiers; ty } ->
      let constness = constness t node qualifiers in
      structure t node ~name ty |> qualified t node constness
  | Ty_pointer { pointee; _ } ->
      Ty.mutable_ (Pointer (structure t node ~name:None pointee))
  | Ty_optional { suffix; inner } ->
      Ty.mutable_ (optional t suffix (structure t node ~name:None inner))
  | Ty_array { length = Length length; elem; _ } ->
      written_array t length (element t node elem)
  | Ty_array { suffix; length = Length_inferred; elem } ->
      ignore (element t node elem);
      Ty.mutable_ (rejected t suffix nothing_to_count)
  | Ty_slice { elem; _ } -> Ty.mutable_ (Slice (element t node elem))
  | Ty_function { suffix; result } ->
      Ty.mutable_ (Function (signature t node suffix result))

and element t node written =
  structure t node ~name:None written |> complete t node

and signature t node suffix result : Ty.signature =
  let result = structure t node ~name:None result |> not_function t node in
  {
    result = Ty.copied result.ty;
    params = List.map (param t) (Fn_suffix.params suffix);
    is_variadic = Option.is_some (Fn_suffix.variadic suffix);
  }

and param t node =
  List.iter (report t) (Annotation.attributes (Param.attributes node));
  match Param.ty node with
  | None -> Error
  | Some ty -> (any t ty ~name:None |> object_ t ty).ty |> Ty.copied

and any t node ~name =
  Type.structure node
  |> Option.fold ~none:(Ty.mutable_ Error) ~some:(structure t node ~name)

let result t node =
  (any t node ~name:None |> not_function t node).ty |> Ty.copied

let definition t ~name node = any t node ~name:(Some name)

let definition_of_abstract t ~name node =
  definition t ~name node |> object_ t node

let value t node = any t node ~name:None |> complete t node
let value_named t path = t.name t path |> complete t path

(* The number of values that an initializer gives an array. *)
let counted_array t suffix initializer_ element =
  match initializer_ with
  | None -> Ty.mutable_ (rejected t suffix nothing_to_count)
  | Some (Expr_braced braced) ->
      let length = Z.of_int (List.length (Expr_braced.items braced)) in
      array_of t ~at:(span braced) length element
  | Some _ ->
      Ty.mutable_
        (not_implemented t suffix "counting the elements of this initializer is")

let variable t node =
  match Type.structure node with
  | Some (Ty_array { suffix; length = Length_inferred; elem }) ->
      let element = element t node elem in
      fun ~initializer_ -> counted_array t suffix initializer_ element
  | Some _ | None ->
      let ty = value t node in
      fun ~initializer_:_ -> ty

let either t node =
  let rec structure = function
    | Either_name path -> value_named t path
    | Either_array { length = None; _ } -> Ty.mutable_ Error
    | Either_array { length = Some length; elem } ->
        written_array t length (structure elem)
    | Either_function { result; params } ->
        let passed ty = Ty.copied (structure ty).ty in
        let params = List.map passed params in
        let result = passed result in
        Ty.mutable_ (Function { params; result; is_variadic = false })
        |> complete t node
  in
  Type_or_expr.as_type node
  |> Option.fold ~none:(Ty.mutable_ Error) ~some:structure

(* Structs *)

type member = { field : Ty.field; span : Source.Span.t }

let member t slot node =
  match (Field.width node, Option.map Token.name (Field.name node)) with
  | Some _, _ ->
      ignore (not_implemented t node "bit-fields are");
      None
  | None, Some (Some name) ->
      span node |> Option.map (fun span -> { field = { name; slot }; span })
  | None, (Some None | None) -> None

let members t = function
  | Member_static_assert node ->
      ignore (not_implemented t node "`static_assert` is");
      []
  | Member_error _ -> []
  | Member_fields node -> (
      List.iter (report t) (Annotation.attributes (Member.attributes node));
      List.iter (report t) (Annotation.alignas (Member.alignas node));
      let slot =
        Member.ty node |> Option.fold ~none:(Ty.mutable_ Error) ~some:(value t)
      in
      match Member.fields node with
      | [] ->
          ignore (not_implemented t node "anonymous members are");
          []
      | fields -> List.filter_map (member t slot) fields)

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
  if Ty.holds_by_value t.structs id field.slot.ty then (
    report t (contains_itself span);
    { field with slot = Ty.mutable_ Error })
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

(* The rest of the type has been elaborated, and is not reported again. *)
let param_constness t node =
  let is_const (token : Token.t) = token.kind = Const in
  let rec written : ty -> Ty.constness = function
    | Ty_qualified { qualifiers; _ } when List.exists is_const qualifiers ->
        Const
    | Ty_qualified { ty; _ } | Ty_array { elem = ty; _ } -> written ty
    | Ty_specifier (Spec_name node) -> (named t node).constness
    | Ty_specifier
        ( Spec_basic _ | Spec_error _ | Spec_struct _ | Spec_enum _
        | Spec_enum_union _ | Spec_tag _ | Spec_typeof _ )
    | Ty_pointer _ | Ty_optional _ | Ty_slice _ | Ty_function _ ->
        Mutable
  in
  Type.structure node |> Option.fold ~none:Ty.Mutable ~some:written
