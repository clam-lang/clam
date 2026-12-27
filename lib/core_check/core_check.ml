open Core
module Body_id = Symbol.Body_id

(* What is wrong, before and after it is known where. *)
exception Disagrees of string
exception Found of string

let disagrees format =
  Format.kasprintf (fun reason -> raise (Disagrees reason)) format

(* Only the innermost part that is wrong is shown. *)
let within pp part f =
  match f () with
  | result -> result
  | exception Disagrees reason ->
      raise (Found (Format.asprintf "%s in `%a`" reason pp part))

(* The first import of each. One from a header says its type itself. *)
type imports = { native : import Symbol.Map.t; c : import String.Map.t }

type env = {
  adts : adt Body_id.Map.t;
  imports : imports;
  result : ty;  (** of the function *)
}

let expect expected found =
  if found <> expected then
    disagrees "expected `%a`, found `%a`" Core_text.pp_ty expected
      Core_text.pp_ty found

let expect_kind kind found =
  disagrees "expected %s, found `%a`" kind Core_text.pp_ty found

let size = Integer Integer.size

let is_pointer = function
  | Pointer _ | Function_pointer _ -> true
  | Void | Integer _ | Floating _ | Bool | Adt _ | Abstract _ | Array _
  | Slice _ ->
      false

let is_integer = function
  | Integer _ -> true
  | Floating _ | Bool | Pointer _ | Void | Function_pointer _ | Adt _
  | Abstract _ | Array _ | Slice _ ->
      false

let is_floating = function
  | Floating _ -> true
  | Integer _ | Bool | Pointer _ | Void | Function_pointer _ | Adt _
  | Abstract _ | Array _ | Slice _ ->
      false

let expect_integer ty = if not (is_integer ty) then expect_kind "an integer" ty
let expect_pointer ty = if not (is_pointer ty) then expect_kind "a pointer" ty

let expect_comparable = function
  | Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ -> ()
  | (Void | Adt _ | Abstract _ | Array _ | Slice _) as ty ->
      expect_kind "a number, a `bool`, or a pointer" ty

let expect_aggregate = function
  | Void | Adt _ | Array _ -> ()
  | ( Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _
    | Abstract _ | Slice _ ) as ty ->
      expect_kind "`void`, an array, a struct or a union" ty

let expect_pointee = function
  | Pointer _ -> ()
  | ( Integer _ | Floating _ | Bool | Void | Function_pointer _ | Adt _
    | Abstract _ | Array _ | Slice _ ) as ty ->
      expect_kind "a pointer to a value" ty

(* What is abstract has no size here. *)
let rec expect_value = function
  | Abstract _ as ty -> expect_kind "a type whose size is known" ty
  | Array { element; _ } -> expect_value element
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Adt _ | Slice _ ->
      ()

let expect_slice = function
  | Slice _ -> ()
  | ( Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
    | Adt _ | Abstract _ | Array _ ) as ty ->
      expect_kind "a slice" ty

let is_castable ~from ~into =
  match into with
  | Integer _ -> is_pointer from || is_integer from || from = Bool
  | Floating _ -> is_integer from || is_floating from || from = Bool
  | Pointer _ | Function_pointer _ -> is_pointer from || is_integer from
  | Void | Bool | Adt _ | Abstract _ | Array _ | Slice _ -> false

(* Structs, unions and enum unions *)

let body env id =
  match Body_id.Map.find_opt id env.adts with
  | Some { body; _ } -> body
  | None -> disagrees "a type whose body is not known"

let body_of env = function
  | Adt id -> body env id
  | ( Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
    | Abstract _ | Array _ | Slice _ ) as ty ->
      expect_kind "a struct, a union, or an enum union" ty

(* Whether the place is a bit-field, which the last projection says. *)
let rec is_bit_field = function
  | [] -> false
  | [ Member { member = { is_bit_field; _ }; _ } ] -> is_bit_field
  | _ :: rest -> is_bit_field rest

let nth list index =
  match List.nth_opt list index with
  | Some found -> found
  | None -> disagrees "there is no member %d" index

(* A bit-field can be laid out as another integer type than its own. *)
let expect_in_field field found =
  match field with
  | Whole ty | Bits { ty = Bool as ty; _ } -> expect ty found
  | Bits _ -> expect_integer found
  | Padding _ -> disagrees "padding is not a member"

let expect_member env outer ({ index; is_bit_field; _ } : member) found =
  match body_of env outer with
  | Struct fields | Union fields -> (
      let field = nth fields index in
      expect_in_field field found;
      match (field, is_bit_field) with
      | Whole _, false | (Bits _ | Padding _), true -> ()
      | Whole _, true -> disagrees "the member is not a bit-field"
      | (Bits _ | Padding _), false -> disagrees "the member is a bit-field")
  | Enum_union _ -> disagrees "an enum union has no members"

let cases env outer =
  match body_of env outer with
  | Enum_union { tag; payloads } -> (tag, payloads)
  | Struct _ | Union _ -> expect_kind "an enum union" outer

let payload env outer (case : member) =
  let _, payloads = cases env outer in
  nth payloads case.index

let expect_payload env outer case found = expect (payload env outer case) found

let expect_case env outer case ~tag ~payload:found ~check =
  let expected, _ = cases env outer in
  expect (Integer expected) (Integer tag);
  check (payload env outer case) found

let is_member = function Whole _ | Bits _ -> true | Padding _ -> false

(* The fields that a struct has a value for. *)
let fields env id =
  match body env id with
  | Struct fields -> List.filter is_member fields
  | Union _ | Enum_union _ -> expect_kind "a struct" (Adt id)

let iter_pairs ~what f expected found =
  if List.compare_lengths expected found <> 0 then
    disagrees "expected %d %s, found %d" (List.length expected) what
      (List.length found);
  List.iter2 f expected found

(* Globals *)

let by_global imports =
  let add import ({ native; c } as others) =
    match import with
    | Import_function (global, _) | Import_variable (global, _) -> (
        match global with
        | Native symbol ->
            { others with native = Symbol.Map.add symbol import native }
        | C_symbol name -> { others with c = String.Map.add name import c }
        | Header_function _ | Header_variable _ -> others)
    | Import_header _ -> others
  in
  List.fold_right add imports
    { native = Symbol.Map.empty; c = String.Map.empty }

let import_of { imports = { native; c }; _ } = function
  | Native symbol -> Symbol.Map.find_opt symbol native
  | C_symbol name -> String.Map.find_opt name c
  | Header_function _ | Header_variable _ -> None

let variable_ty env global =
  match global with
  | Header_variable { ty; _ } -> ty
  | Header_function _ -> disagrees "a function is not a variable"
  | Native _ | C_symbol _ -> (
      match import_of env global with
      | Some (Import_variable (_, ty)) -> ty
      | Some (Import_function _ | Import_header _) | None ->
          disagrees "a variable that is not imported")

let function_signature env global =
  match import_of env global with
  | Some (Import_function (_, signature)) -> signature
  | Some (Import_variable _ | Import_header _) | None ->
      disagrees "a function that is not imported"

(* Places *)

let expect_index expect_ty = function
  | Index_local { ty; _ } -> expect_ty ty
  | Index_constant { ty; _ } -> expect_ty (Integer ty)

(* A step from a place of type [outer]. *)
let projection env outer = function
  | Deref -> expect_pointee outer
  | Pointed_element index ->
      expect_pointee outer;
      expect_value (Core_type.pointee outer);
      expect_index expect_integer index
  | Member { member; ty } -> expect_member env outer member ty
  | Payload { member; ty } -> expect_payload env outer member ty
  | Tag ty ->
      let tag, _ = cases env outer in
      expect (Integer tag) (Integer ty)
  | Slice_pointer | Slice_length -> expect_slice outer
  | Element index -> (
      expect_index (expect size) index;
      match outer with
      | Array _ -> ()
      | ( Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
        | Adt _ | Abstract _ | Slice _ ) as ty ->
          expect_kind "an array" ty)

let root env = function
  | Local _ -> ()
  | Global { global; ty } -> expect (variable_ty env global) ty

let projected env outer projections : ty =
  let step outer next =
    projection env outer next;
    Core_type.of_projection outer next
  in
  List.fold ~init:outer step projections

let place env ({ root = from; projections } as p) : ty =
  within Core_text.pp_place p (fun () ->
      root env from;
      projected env (Core_type.of_root from) projections)

let expect_address projections =
  if is_bit_field projections then disagrees "a bit-field has no address"

let address_of env ({ projections; _ } as p) =
  expect_address projections;
  ignore (place env p)

(* Values *)

let constant env = function
  | Integer_value _ | Floating_value _ | Bool_value _ | Text _
  | Pointer_to_nothing _ ->
      ()
  | Function { global = (Native _ | C_symbol _) as global; signature } ->
      expect
        (Function_pointer (function_signature env global))
        (Function_pointer signature)
  | Function { global = Header_function _; _ } -> ()
  | Function { global = Header_variable _; _ } ->
      disagrees "a variable is not a function"
  | Null ty -> expect_pointer ty
  | Zero ty -> expect_aggregate ty

let aggregate env part = function
  | Make_struct (id, values) ->
      let values = List.map part values in
      iter_pairs ~what:"members" expect_in_field (fields env id) values
  | Make_union { id; member; value } ->
      expect_member env (Adt id) member (part value)
  | Make_case { id; case; tag; payload } ->
      expect_case env (Adt id) case ~tag ~payload ~check:(fun ty value ->
          expect ty (part value))
  | Make_array { element; values } ->
      List.iter (fun value -> expect element (part value)) values
  | Make_slice { element; pointer; length } ->
      expect (Pointer element) (part pointer);
      expect size (part length)

let cast ~from ~into =
  if not (is_castable ~from ~into) then
    disagrees "cannot cast `%a` to `%a`" Core_text.pp_ty from Core_text.pp_ty
      into

(* What has a value has a size. *)
let sized ty =
  expect_value ty;
  ty

let operand env e : ty =
  within Core_text.pp_operand e (fun () ->
      match e with
      | Constant value ->
          constant env value;
          sized (Core_type.of_operand e)
      | Load from -> sized (place env from))

(* The count of a shift can have any integer type. *)
let arith env op ty lhs rhs =
  expect (Integer (Integer.promoted ty)) (Integer ty);
  expect (Integer ty) (operand env lhs);
  let rhs = operand env rhs in
  match (op : Operator.arith) with
  | Shl | Shr -> expect_integer rhs
  | Add | Sub | Mul | Div | Rem | Bit_and | Bit_xor | Bit_or ->
      expect (Integer ty) rhs

let parts_of_rvalue env = function
  | Use value -> ignore (operand env value)
  | Address_of p -> address_of env p
  | Aggregate parts -> aggregate env (operand env) parts
  | Check_position { ty; value; limit; _ } ->
      expect (Integer ty) (operand env value);
      expect size (operand env limit)
  | Cast (into, value) -> cast ~from:(operand env value) ~into
  | In_range { ty; value; _ } | Bit_not (ty, value) ->
      expect (Integer ty) (operand env value)
  | Floating_to_integer { from; value; _ } ->
      expect (Floating from) (operand env value)
  | Assert_present { ty; pointer; _ } ->
      expect_pointer ty;
      expect ty (operand env pointer)
  | Arith { op; ty; lhs; rhs; _ } -> arith env op ty lhs rhs
  | Floating_arith { ty; lhs; rhs; _ } ->
      expect (Floating ty) (operand env lhs);
      expect (Floating ty) (operand env rhs)
  | Floating_negate value ->
      let ty = operand env value in
      if not (is_floating ty) then expect_kind "a floating number" ty
  | Compare (_, a, b) ->
      let a = operand env a in
      expect_comparable a;
      expect a (operand env b)
  | Not value -> expect Bool (operand env value)

let rvalue env e : ty =
  within Core_text.pp_rvalue e (fun () ->
      parts_of_rvalue env e;
      sized (Core_type.of_rvalue e))

(* The values of variables *)

(* Whether it leads to a part that is known before the program starts. *)
let is_known = function
  | Member _ | Element (Index_constant _) -> true
  | Element (Index_local _)
  | Deref | Tag _ | Payload _ | Slice_pointer | Slice_length | Pointed_element _
    ->
      false

let rec is_address_of_variable : static -> bool = function
  | Address_of { root; projections } ->
      is_variable root && List.for_all is_known projections
  | Cast (_, pointer) -> is_address_of_variable pointer
  | Constant _ | Aggregate _ -> false

and is_variable = function
  | Variable _ -> true
  | Pointed_to pointer -> is_address_of_variable pointer

let expect_address_of_variable e =
  if not (is_address_of_variable e) then
    disagrees "expected the address of a variable"

let rec static env (e : static) : ty =
  within Core_text.pp_static e (fun () ->
      (match e with
      | Constant value -> constant env value
      | Address_of { root; projections } ->
          expect_address projections;
          ignore (projected env (static_root env root) projections);
          expect_address_of_variable e
      | Cast (into, value) ->
          let from = static env value in
          if not (is_pointer from && is_pointer into) then
            disagrees "expected a cast from a pointer to a pointer";
          cast ~from ~into
      | Aggregate parts -> aggregate env (static env) parts);
      sized (Core_type.of_static e))

and static_root env = function
  | Variable { global; ty } ->
      expect (variable_ty env global) ty;
      ty
  | Pointed_to pointer ->
      let pointer = static env pointer in
      expect_pointee pointer;
      Core_type.pointee pointer

(* Statements *)

type extra = Allowed | Not_allowed

let rec arguments params args ~extra =
  match (params, args) with
  | param :: params, arg :: args ->
      expect param arg;
      arguments params args ~extra
  | [], [] -> ()
  | [], _ :: _ -> (
      match extra with
      | Allowed -> ()
      | Not_allowed -> disagrees "too many arguments")
  | _ :: _, [] -> disagrees "too few arguments"

let declared ({ ty; _ } : local) =
  expect_value ty;
  ty

let expect_result ty =
  match declared ty with
  | Void -> disagrees "the result of a call is a `void`"
  | ( Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ | Adt _
    | Abstract _ | Array _ | Slice _ ) as ty ->
      ty

let call env result callee args =
  let result = Option.map expect_result result in
  let args = List.map (operand env) args in
  let signature ({ params; result = gives; is_variadic } : signature) =
    arguments params args ~extra:(if is_variadic then Allowed else Not_allowed);
    Option.iter (expect gives) result
  in
  match callee with
  | Direct (Header_function { params; _ }) ->
      let params = List.map (fun (ty, _) -> ty) params in
      arguments params args ~extra:Allowed
  | Direct global -> signature (function_signature env global)
  | Indirect pointer -> (
      match operand env pointer with
      | Function_pointer called -> signature called
      | ( Integer _ | Floating _ | Bool | Pointer _ | Void | Adt _ | Abstract _
        | Array _ | Slice _ ) as ty ->
          expect_kind "a pointer to a function" ty)
  | Header_expression _ -> arguments [] args ~extra:Not_allowed

let rec stmt env s =
  match s with
  | Declare (local, value) ->
      within_stmt s (fun () ->
          let ty = declared local in
          Option.iter (fun value -> expect ty (rvalue env value)) value)
  | Read_volatile (local, source) ->
      within_stmt s (fun () -> expect (declared local) (place env source))
  | Assign (target, value) ->
      within_stmt s (fun () -> expect (place env target) (rvalue env value))
  | Write_volatile (target, value) ->
      within_stmt s (fun () -> expect (place env target) (operand env value))
  | Call { result; callee; args } ->
      within_stmt s (fun () -> call env result callee args)
  | If { condition; then_; else_ } ->
      within Core_text.pp_operand condition (fun () ->
          expect Bool (operand env condition));
      List.iter (stmt env) (then_ @ else_)
  | Loop { body; _ } | Labeled (_, body) | Block body ->
      List.iter (stmt env) body
  | Switch { value; cases; _ } -> switch env value cases
  | Return value ->
      within_stmt s (fun () -> expect env.result (operand env value))
  | Break _ | Fail _ -> ()

and within_stmt s f = within Core_text.pp_stmt s f

and switch env value cases =
  let ty = operand env value in
  List.concat_map (fun (constants, _) -> constants) cases
  |> List.iter (fun constant -> expect ty (operand env (Constant constant)))

let function_ env ({ symbol; params; result; body } : fn) =
  let types = List.map declared params in
  (match import_of env (Native symbol) with
  | Some (Import_function (_, signature)) ->
      arguments signature.params types ~extra:Not_allowed;
      expect signature.result result
  | Some (Import_variable _ | Import_header _) | None -> ());
  List.iter (stmt { env with result }) body

let variable env ({ symbol; ty; value } : variable) =
  expect (variable_ty env (Native symbol)) ty;
  expect ty (static env value)

let definition symbol check =
  let located reason =
    raise (Found (Format.asprintf "%a: %s" Symbol.pp symbol reason))
  in
  match check () with
  | () -> ()
  | exception (Disagrees reason | Found reason) -> located reason

let run ({ adts; imports; variables; functions; _ } : t) =
  let env = { adts; imports = by_global imports; result = Void } in
  match
    List.iter
      (fun (v : variable) -> definition v.symbol (fun () -> variable env v))
      variables;
    List.iter
      (fun (f : fn) -> definition f.symbol (fun () -> function_ env f))
      functions
  with
  | () -> Ok ()
  | exception Found reason -> Error reason
