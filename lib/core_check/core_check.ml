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
  structs : struct_ Body_id.Map.t;
  imports : imports;
  result : ty option;  (** of the function *)
}

let expect expected found =
  if found <> expected then
    disagrees "expected `%a`, found `%a`" Core_text.pp_ty expected
      Core_text.pp_ty found

let expect_kind kind found =
  disagrees "expected %s, found `%a`" kind Core_text.pp_ty found

let size = Integer Integer.size

let is_pointer = function
  | Pointer _ | Void_pointer | Function_pointer -> true
  | Integer _ | Floating _ | Bool | Struct _ | Abstract _ | Array _ | Slice _ ->
      false

let is_integer = function
  | Integer _ -> true
  | Floating _ | Bool | Pointer _ | Void_pointer | Function_pointer | Struct _
  | Abstract _ | Array _ | Slice _ ->
      false

let is_floating = function
  | Floating _ -> true
  | Integer _ | Bool | Pointer _ | Void_pointer | Function_pointer | Struct _
  | Abstract _ | Array _ | Slice _ ->
      false

let expect_integer ty = if not (is_integer ty) then expect_kind "an integer" ty
let expect_pointer ty = if not (is_pointer ty) then expect_kind "a pointer" ty

let expect_comparable = function
  | Integer _ | Floating _ | Bool | Pointer _ | Void_pointer | Function_pointer
    ->
      ()
  | (Struct _ | Abstract _ | Array _ | Slice _) as ty ->
      expect_kind "a number, a `bool`, or a pointer" ty

let expect_aggregate = function
  | Struct _ | Array _ -> ()
  | ( Integer _ | Floating _ | Bool | Pointer _ | Void_pointer
    | Function_pointer | Abstract _ | Slice _ ) as ty ->
      expect_kind "an array, a struct or a union" ty

let expect_pointee = function
  | Pointer _ -> ()
  | ( Integer _ | Floating _ | Bool | Void_pointer | Function_pointer | Struct _
    | Abstract _ | Array _ | Slice _ ) as ty ->
      expect_kind "a pointer to a value" ty

(* What is abstract has no size here. *)
let rec expect_value = function
  | Abstract _ as ty -> expect_kind "a type whose size is known" ty
  | Array { element; _ } -> expect_value element
  | Integer _ | Floating _ | Bool | Pointer _ | Void_pointer | Function_pointer
  | Struct _ | Slice _ ->
      ()

let expect_slice = function
  | Slice _ -> ()
  | ( Integer _ | Floating _ | Bool | Pointer _ | Void_pointer
    | Function_pointer | Struct _ | Abstract _ | Array _ ) as ty ->
      expect_kind "a slice" ty

let is_castable ~from ~into =
  match into with
  | Integer _ -> is_pointer from || is_integer from || from = Bool
  | Floating _ -> is_integer from || is_floating from || from = Bool
  | Pointer _ | Void_pointer | Function_pointer ->
      is_pointer from || is_integer from
  | Bool | Struct _ | Abstract _ | Array _ | Slice _ -> false

(* Structs *)

let body env id =
  match Body_id.Map.find_opt id env.structs with
  | Some { body; _ } -> body
  | None -> disagrees "a struct whose body is not known"

let body_of env = function
  | Struct id -> body env id
  | ( Integer _ | Floating _ | Bool | Pointer _ | Void_pointer
    | Function_pointer | Abstract _ | Array _ | Slice _ ) as ty ->
      expect_kind "a struct" ty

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
  | Members fields | Alternatives fields -> (
      let field = nth fields index in
      expect_in_field field found;
      match (field, is_bit_field) with
      | Whole _, false | (Bits _ | Padding _), true -> ()
      | Whole _, true -> disagrees "the member is not a bit-field"
      | (Bits _ | Padding _), false -> disagrees "the member is a bit-field")
  | Cases _ -> disagrees "an enum union has no members"

let cases env outer =
  match body_of env outer with
  | Cases { tag; payloads } -> (tag, payloads)
  | Members _ | Alternatives _ -> expect_kind "an enum union" outer

let payload env outer (case : member) =
  let _, payloads = cases env outer in
  nth payloads case.index

let expect_payload env outer case found =
  match payload env outer case with
  | Some ty -> expect ty found
  | None -> disagrees "the case has no payload"

let expect_case env outer case ~tag ~payload:found ~check =
  let expected, _ = cases env outer in
  expect (Integer expected) (Integer tag);
  match (payload env outer case, found) with
  | Some ty, Some value -> check ty value
  | None, None -> ()
  | Some _, None -> disagrees "the payload is missing"
  | None, Some _ -> disagrees "the case has no payload"

let is_member = function Whole _ | Bits _ -> true | Padding _ -> false

(* The fields that a struct has a value for. *)
let fields env id =
  match body env id with
  | Members fields -> List.filter is_member fields
  | Alternatives _ | Cases _ -> expect_kind "a struct" (Struct id)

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
  | Constant constant -> scalar constant
  | Load p | Address_of p -> ignore (place env p)
  | Member_of { value; member; ty } ->
      expect_member env (expr env value) member ty
  | Make_struct (id, values) ->
      let values = List.map (expr env) values in
      iter_pairs ~what:"members" expect_in_field (fields env id) values
  | Make_union { id; member; value } ->
      expect_member env (Struct id) member (expr env value)
  | Make_case { id; case; tag; payload } ->
      expect_case env (Struct id) case ~tag ~payload ~check:(fun ty value ->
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
      | ( Integer _ | Floating _ | Bool | Pointer _ | Void_pointer
        | Function_pointer | Struct _ | Abstract _ | Slice _ ) as ty ->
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

and scalar = function
  | Integer_value _ | Floating_value _ | Bool_value _ | Function _ | Text _ ->
      ()
  | Null ty -> expect_pointer ty
  | Address _ | Struct_value _ | Union_value _ | Case_value _ | Array_value _
  | Zero_value | Slice_value _ ->
      disagrees "a constant that is only for the value of a variable"

(* The values of variables *)

(* C converts the address of anything to `void*`. *)
let expect_address expected found =
  match expected with Void_pointer -> () | _ -> expect expected found

let step env outer = function
  | To_element _ -> (
      match outer with
      | Array { element; _ } -> element
      | _ -> expect_kind "an array" outer)
  | To_member { index; _ } -> (
      match body_of env outer with
      | Members fields | Alternatives fields -> (
          match nth fields index with
          | Whole ty -> ty
          | Bits _ | Padding _ -> disagrees "a bit-field has no address")
      | Cases _ -> disagrees "an enum union has no members")

let address_ty env { global; path } =
  Pointer (List.fold ~init:(variable_ty env global) (step env) path)

let expect_length length values =
  if List.compare_length_with values length <> 0 then
    disagrees "expected %d elements, found %d" length (List.length values)

let rec constant env ty value =
  within Core_text.pp_constant value (fun () -> parts_of_constant env ty value)

and parts_of_constant env ty = function
  | (Integer_value _ | Floating_value _ | Bool_value _ | Null _ | Function _) as
    value ->
      scalar value;
      expect ty (Core_type.of_expr (Constant value))
  | Text _ as value -> expect_address ty (Core_type.of_expr (Constant value))
  | Address address -> expect_address ty (address_ty env address)
  | Struct_value values -> (
      match ty with
      | Struct id ->
          iter_pairs ~what:"members" (in_field env) (fields env id) values
      | _ -> expect_kind "a struct" ty)
  | Union_value { member; value } -> (
      match body_of env ty with
      | Alternatives fields -> in_field env (nth fields member.index) value
      | Members _ | Cases _ -> expect_kind "a union" ty)
  | Case_value { case; tag; payload } ->
      expect_case env ty case ~tag ~payload ~check:(constant env)
  | Array_value values -> (
      match ty with
      | Array { element; length } ->
          expect_length length values;
          List.iter (constant env element) values
      | _ -> expect_kind "an array" ty)
  | Zero_value -> expect_aggregate ty
  | Slice_value { element; elements = values; length } ->
      expect ty (Slice element);
      elements env element values ~length

and in_field env field value =
  match (field, value) with
  | Whole ty, _ | Bits { ty = Bool as ty; _ }, _ -> constant env ty value
  | Bits _, Integer_value _ -> ()
  | (Bits _ | Padding _), _ -> disagrees "expected an integer"

and elements env element values ~length =
  match values with
  | Unnamed values ->
      expect_length length values;
      List.iter (constant env element) values
  | Starting_at address -> expect (Pointer element) (address_ty env address)
  | Text_units _ -> expect_integer element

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

let expect_result expected found =
  match (expected, found) with
  | Some expected, Some found -> expect expected found
  | None, None -> ()
  | Some _, None -> disagrees "the result is missing"
  | None, Some _ -> disagrees "there is no result"

let declared ({ ty; _ } : local) =
  expect_value ty;
  ty

let call env result callee args =
  let result = Option.map declared result in
  let args = List.map (expr env) args in
  let signature ({ params; result = gives; is_variadic } : signature) =
    arguments params args ~extra:(if is_variadic then Allowed else Not_allowed);
    expect_result gives result
  in
  match callee with
  | Direct (Header_function { params; _ }) ->
      let params = List.map (fun (ty, _) -> ty) params in
      arguments params args ~extra:Allowed
  | Direct global -> signature (function_signature env global)
  | Through { pointer; signature = called } ->
      expect Function_pointer (expr env pointer);
      signature called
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
  | Return value ->
      within_stmt s (fun () ->
          expect_result env.result (Option.map (expr env) value))
  | Break _ | Fail _ -> ()

and within_stmt s f = within Core_text.pp_stmt s f

and switch env value cases =
  let ty = expr env value in
  List.concat_map (fun (constants, _) -> constants) cases
  |> List.iter (constant env ty)

let function_ env ({ symbol; params; result; body } : fn) =
  let types = List.map declared params in
  (match import_of env (Native symbol) with
  | Some (Import_function (_, signature)) ->
      arguments signature.params types ~extra:Not_allowed;
      expect_result signature.result result
  | Some (Import_variable _ | Import_header _) | None -> ());
  List.iter (stmt { env with result }) body

let variable env ({ symbol; ty; value } : variable) =
  expect (variable_ty env (Native symbol)) ty;
  constant env ty value

let definition symbol check =
  let located reason =
    raise (Found (Format.asprintf "%a: %s" Symbol.pp symbol reason))
  in
  match check () with
  | () -> ()
  | exception (Disagrees reason | Found reason) -> located reason

let run ({ structs; imports; variables; functions; _ } : t) =
  let env = { structs; imports = by_global imports; result = None } in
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
