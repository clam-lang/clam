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

module Indexes = Map.Make (Int)

type env = {
  adts : adt Body_id.Map.t;
  imports : imports;
  unnamed : ty Indexes.t;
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

let is_bit_field = function
  | Member { member = { is_bit_field; _ }; _ } -> is_bit_field
  | Local _ | Global _ | Deref _ | Tag _ | Payload _ | Element _
  | Pointed_element _ ->
      false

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
        | Header_function _ | Header_variable _ | Unnamed _ -> others)
    | Import_header _ -> others
  in
  List.fold_right add imports
    { native = Symbol.Map.empty; c = String.Map.empty }

let import_of { imports = { native; c }; _ } = function
  | Native symbol -> Symbol.Map.find_opt symbol native
  | C_symbol name -> String.Map.find_opt name c
  | Header_function _ | Header_variable _ | Unnamed _ -> None

let variable_ty env global =
  match global with
  | Header_variable { ty; _ } -> ty
  | Header_function _ -> disagrees "a function is not a variable"
  | Unnamed index -> (
      match Indexes.find_opt index env.unnamed with
      | Some ty -> ty
      | None -> disagrees "an unnamed array that is not defined")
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

(* Expressions *)

let rec expr env e : ty =
  within Core_text.pp_expr e (fun () ->
      parts_of_expr env e;
      let ty = Core_type.of_expr e in
      expect_value ty;
      ty)

and place env p : ty =
  within Core_text.pp_place p (fun () -> parts_of_place env p);
  Core_type.of_place p

and parts_of_expr env = function
  | Constant constant -> scalar env constant
  | Load p -> ignore (place env p)
  | Address_of p ->
      if is_bit_field p then disagrees "a bit-field has no address";
      ignore (place env p)
  | Member_of { value; member; ty } ->
      expect_member env (expr env value) member ty
  | Make_struct (id, values) ->
      let values = List.map (expr env) values in
      iter_pairs ~what:"members" expect_in_field (fields env id) values
  | Make_union { id; member; value } ->
      expect_member env (Adt id) member (expr env value)
  | Make_case { id; case; tag; payload } ->
      expect_case env (Adt id) case ~tag ~payload ~check:(fun ty value ->
          expect ty (expr env value))
  | Make_array { element; values } ->
      List.iter (fun value -> expect element (expr env value)) values
  | Zero ty -> expect_aggregate ty
  | Make_slice { element; pointer; length } ->
      expect (Pointer element) (expr env pointer);
      expect size (expr env length)
  | Pointer_to_nothing _ -> ()
  | Slice_pointer slice | Slice_length slice -> expect_slice (expr env slice)
  | Check_position { ty; value; limit; _ } ->
      expect (Integer ty) (expr env value);
      expect size (expr env limit)
  | Cast (into, operand) -> cast ~from:(expr env operand) ~into
  | In_range { ty; value; _ } | Bit_not (ty, value) ->
      expect (Integer ty) (expr env value)
  | Floating_to_integer { from; value; _ } ->
      expect (Floating from) (expr env value)
  | Assert_present { ty; pointer; _ } ->
      expect_pointer ty;
      expect ty (expr env pointer)
  | Arith { op; ty; lhs; rhs; _ } -> arith env op ty lhs rhs
  | Floating_arith { ty; lhs; rhs; _ } ->
      expect (Floating ty) (expr env lhs);
      expect (Floating ty) (expr env rhs)
  | Floating_negate operand ->
      let ty = expr env operand in
      if not (is_floating ty) then expect_kind "a floating number" ty
  | Compare (_, a, b) ->
      let a = expr env a in
      expect_comparable a;
      expect a (expr env b)
  | Not operand -> expect Bool (expr env operand)
  | Select { condition; then_; else_ } ->
      expect Bool (expr env condition);
      let then_ = expr env then_ in
      expect then_ (expr env else_)

and parts_of_place env : place -> unit = function
  | Local _ -> ()
  | Global { global; ty } -> expect (variable_ty env global) ty
  | Deref pointer -> expect_pointee (expr env pointer)
  | Pointed_element (pointer, index) ->
      let ty = expr env pointer in
      expect_pointee ty;
      expect_value (Core_type.pointee ty);
      expect_integer (expr env index)
  | Member { place = outer; member; ty } ->
      expect_member env (place env outer) member ty
  | Payload { place = outer; member; ty } ->
      expect_payload env (place env outer) member ty
  | Tag { place = outer; ty } ->
      let tag, _ = cases env (place env outer) in
      expect (Integer tag) (Integer ty)
  | Element (array, index) -> (
      expect size (expr env index);
      match place env array with
      | Array _ -> ()
      | ( Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
        | Adt _ | Abstract _ | Slice _ ) as ty ->
          expect_kind "an array" ty)

and cast ~from ~into =
  if not (is_castable ~from ~into) then
    disagrees "cannot cast `%a` to `%a`" Core_text.pp_ty from Core_text.pp_ty
      into

(* The count of a shift can have any integer type. *)
and arith env op ty lhs rhs =
  expect (Integer (Integer.promoted ty)) (Integer ty);
  expect (Integer ty) (expr env lhs);
  let rhs = expr env rhs in
  match (op : Operator.arith) with
  | Shl | Shr -> expect_integer rhs
  | Add | Sub | Mul | Div | Rem | Bit_and | Bit_xor | Bit_or ->
      expect (Integer ty) rhs

and scalar env = function
  | Integer_value _ | Floating_value _ | Bool_value _ | Text _ -> ()
  | Function { global = (Native _ | C_symbol _) as global; signature } ->
      expect
        (Function_pointer (function_signature env global))
        (Function_pointer signature)
  | Function { global = Header_function _; _ } -> ()
  | Function { global = Header_variable _ | Unnamed _; _ } ->
      disagrees "a variable is not a function"
  | Null ty -> expect_pointer ty

(* The values of variables *)

(* C computes nothing before the program starts. *)
let rec expect_constant e =
  within Core_text.pp_expr e (fun () -> parts_of_constant e)

and parts_of_constant = function
  | Constant _ | Zero _ | Pointer_to_nothing _ -> ()
  | Make_struct (_, values) | Make_array { values; _ } ->
      List.iter expect_constant values
  | Make_union { value; _ } | Make_case { payload = value; _ } ->
      expect_constant value
  | Make_slice { pointer; length; _ } ->
      expect_constant pointer;
      expect_constant length
  | Address_of place -> expect_static place
  | Cast (Pointer _, ((Address_of _ | Constant _) as e)) -> expect_constant e
  | Load _ | Member_of _ | Slice_pointer _ | Slice_length _ | Check_position _
  | Cast _ | Assert_present _ | Arith _ | In_range _ | Floating_to_integer _
  | Bit_not _ | Floating_arith _ | Floating_negate _ | Compare _ | Not _
  | Select _ ->
      disagrees "expected a constant"

(* A place that is known before the program starts. *)
and expect_static = function
  | Global _ -> ()
  | Member { place; _ } -> expect_static place
  | Element (place, index) ->
      expect_static place;
      expect_constant index
  | Local _ | Deref _ | Tag _ | Payload _ | Pointed_element _ ->
      disagrees "expected the address of a variable"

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
  let args = List.map (expr env) args in
  let signature ({ params; result = gives; is_variadic } : signature) =
    arguments params args ~extra:(if is_variadic then Allowed else Not_allowed);
    Option.iter (expect gives) result
  in
  match callee with
  | Direct (Header_function { params; _ }) ->
      let params = List.map (fun (ty, _) -> ty) params in
      arguments params args ~extra:Allowed
  | Direct global -> signature (function_signature env global)
  | Through pointer -> (
      match expr env pointer with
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
          Option.iter (fun value -> expect ty (expr env value)) value)
  | Read_volatile (local, source) ->
      within_stmt s (fun () -> expect (declared local) (place env source))
  | Assign (target, value) | Write_volatile (target, value) ->
      within_stmt s (fun () -> expect (place env target) (expr env value))
  | Call { result; callee; args } ->
      within_stmt s (fun () -> call env result callee args)
  | Discard value -> ignore (expr env value)
  | If { condition; then_; else_ } ->
      within Core_text.pp_expr condition (fun () ->
          expect Bool (expr env condition));
      List.iter (stmt env) (then_ @ else_)
  | Loop { body; _ } | Labeled (_, body) | Block body ->
      List.iter (stmt env) body
  | Switch { value; cases; _ } -> switch env value cases
  | Return value -> within_stmt s (fun () -> expect env.result (expr env value))
  | Break _ | Fail _ -> ()

and within_stmt s f = within Core_text.pp_stmt s f

and switch env value cases =
  let ty = expr env value in
  List.concat_map (fun (constants, _) -> constants) cases
  |> List.iter (fun constant -> expect ty (expr env (Constant constant)))

let function_ env ({ symbol; params; result; body } : fn) =
  let types = List.map declared params in
  (match import_of env (Native symbol) with
  | Some (Import_function (_, signature)) ->
      arguments signature.params types ~extra:Not_allowed;
      expect signature.result result
  | Some (Import_variable _ | Import_header _) | None -> ());
  List.iter (stmt { env with result }) body

let variable env ({ global; ty; value } : variable) =
  expect (variable_ty env global) ty;
  expect ty (expr env value);
  expect_constant value

let by_index variables =
  let add unnamed ({ global; ty; _ } : variable) =
    match global with
    | Unnamed index -> Indexes.add index ty unnamed
    | Native _ | C_symbol _ | Header_function _ | Header_variable _ -> unnamed
  in
  List.fold ~init:Indexes.empty add variables

let definition global check =
  let located reason =
    raise (Found (Format.asprintf "%a: %s" Core_text.pp_global global reason))
  in
  match check () with
  | () -> ()
  | exception (Disagrees reason | Found reason) -> located reason

let run ({ adts; imports; variables; functions; _ } : t) =
  let env =
    {
      adts;
      imports = by_global imports;
      unnamed = by_index variables;
      result = Void;
    }
  in
  match
    List.iter
      (fun (v : variable) -> definition v.global (fun () -> variable env v))
      variables;
    List.iter
      (fun (f : fn) -> definition (Native f.symbol) (fun () -> function_ env f))
      functions
  with
  | () -> Ok ()
  | exception Found reason -> Error reason
