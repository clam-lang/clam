open Core
module Body_id = Symbol.Body_id

type subject = Module | Functor_body

(* What is wrong, before and after it is known where.

   In Core with the mistake `bool %9 = !*a;`, where `a` is an `int`, the calls are
   inside one another. The innermost [within] around the mistake turns the one
   into the other:

   {v
   within `!*a%0`
     within `*a%0`
       raises Disagrees "expected a pointer to a value, found `int`"
     raises Found "expected a pointer to a value, found `int` in `*a%0`"
   lets Found pass, so `!*a%0` is not in the error
   v}

   Neither leaves this module: [run] gives a result. *)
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

(* All the imports of each function and variable: two uses of one can have types
   that C has no difference between. What is from a header has none: a variable
   has its slot with it, and a function its signature in the constant that points
   to it. *)
type imports = {
  native : import list Symbol.Map.t;
  c : import list String.Map.t;
}

module Indices = Map.Make (Int)

(* What is known of a temporary that does not surely have a value. With
   [No_value] it can be given one. With [Maybe_value] it can be neither read nor
   given one, as after an `if` that gives it a value on one side only. *)
type unset = No_value | Maybe_value

type env = {
  subject : subject;
  adts : adt Body_id.Map.t;
  is_assignable : slot -> bool;  (** [Core_type.is_assignable] of [adts] *)
  imports : imports;
  result : ty;  (** of the function *)
  locals : local Indices.t;  (** those in scope *)
  unset : unset Indices.t;  (** the temporaries that can have no value here *)
}

(* Whether something is there only until a functor is applied. *)
let is_in_functor : Symbol.Owner.t -> bool = function
  | Parameter _ | Functor _ -> true
  | In_file _ | Module _ | Module_type | Application _ -> false

let expect expected found =
  if Core_type.compare expected found <> 0 then
    disagrees "expected `%a`, found `%a`" Core_text.pp_ty expected
      Core_text.pp_ty found

let expect_slot expected found =
  if Core_type.compare_slots expected found <> 0 then
    disagrees "expected `%a`, found `%a`" Core_text.pp_slot expected
      Core_text.pp_slot found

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

let has_size_once_applied symbol = function
  | Module -> false
  | Functor_body -> is_in_functor (Symbol.owner symbol)

(* What is abstract has no size here. But in the body of a functor, a type of a
   parameter gets one that has a size, once the functor is applied. *)
let rec expect_value subject = function
  | Abstract symbol when has_size_once_applied symbol subject -> ()
  | Abstract _ as ty -> expect_kind "a type whose size is known" ty
  | Array { element; _ } -> expect_value subject element
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Adt _ | Slice _ ->
      ()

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
  | Slice _ as ty ->
      Struct (Core_type.slice_members (Core_type.slice_element ty))
  | ( Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
    | Abstract _ | Array _ ) as ty ->
      expect_kind "a struct, a union, or an enum union" ty

let nth members index =
  if index < Iarray.length members then Iarray.get members index
  else disagrees "there is no member %d" index

(* [found] is the type of a value for the member, or of the member as a
   projection has it. A bit-field can be laid out as another integer type than
   its own. *)
let expect_in_member declared found =
  match declared with
  | Whole { ty; _ } | Bits { slot = { ty = Bool as ty; _ }; _ } ->
      expect (Core_type.drop_outer_restrict ty) found
  | Bits _ -> expect_integer found
  | Padding _ -> disagrees "padding is not a member"

let member_decl body ({ index; _ } : member) =
  match body with
  | Struct members | Union members -> nth members index
  | Enum_union { payloads; _ } -> Whole (nth payloads index)

let expect_member_of body ({ is_bit_field; _ } as member : member) found =
  let declared = member_decl body member in
  expect_in_member declared found;
  match (declared, is_bit_field) with
  | Whole _, false | (Bits _ | Padding _), true -> ()
  | Whole _, true -> disagrees "the member is not a bit-field"
  | (Bits _ | Padding _), false -> disagrees "the member is a bit-field"

let expect_member env outer member (found : slot) =
  let body = body_of env outer in
  expect_member_of body member (Core_type.drop_outer_restrict found.ty);
  match member_decl body member with
  | Whole slot -> expect_slot slot found
  | Bits { slot = { access; _ }; _ } -> expect_slot { found with access } found
  | Padding _ -> ()

let expect_union env id =
  match body env id with
  | Union _ as union -> union
  | Struct _ | Enum_union _ -> expect_kind "a union" (Adt id)

let cases env outer =
  match body_of env outer with
  | Enum_union { tag; payloads } -> (tag, payloads)
  | Struct _ | Union _ -> expect_kind "an enum union" outer

let payload env outer (case : member) =
  let _, payloads = cases env outer in
  nth payloads case.index

let expect_case env outer case ~tag ~payload:found ~check =
  let expected, _ = cases env outer in
  expect (Integer expected) (Integer tag);
  check (Core_type.drop_outer_restrict (payload env outer case).ty) found

let is_member = function Whole _ | Bits _ -> true | Padding _ -> false

(* The members that a struct has a value for. *)
let members env ty =
  match body_of env ty with
  | Struct members ->
      Iarray.to_list members |> List.filter is_member |> Iarray.of_list
  | Union _ | Enum_union _ -> expect_kind "a struct" ty

let expect_same_length ~what expected found =
  if Iarray.length expected <> Iarray.length found then
    disagrees "expected %d %s, found %d" (Iarray.length expected) what
      (Iarray.length found)

let iter_pairs ~what f expected found =
  expect_same_length ~what expected found;
  Iarray.iter2 f expected found

(* Globals *)

(* From the right, so that the first import of a name is before the others. *)
let by_global imports =
  let add import ({ native; c } as others) =
    let add_first found = Some (import :: Option.value ~default:[] found) in
    match Core_type.imported import with
    | Native symbol ->
        { others with native = Symbol.Map.update symbol add_first native }
    | C_symbol { name; _ } ->
        { others with c = String.Map.update name add_first c }
    | Header_function _ | Header_variable _ | Header_macro _ -> others
  in
  List.fold_right add imports
    { native = Symbol.Map.empty; c = String.Map.empty }

(* The import that declares what is used as [used] says, or else another one of
   the same function or variable. *)
let import_of { imports = { native; c }; _ } used =
  let same_type_or_first imports =
    let imports = Option.value imports ~default:[] in
    match (List.find_opt (Core_type.equal_imports used) imports, imports) with
    | Some import, _ | None, import :: _ -> Some import
    | None, [] -> None
  in
  match Core_type.imported used with
  | Native symbol -> Symbol.Map.find_opt symbol native |> same_type_or_first
  | C_symbol { name; _ } -> String.Map.find_opt name c |> same_type_or_first
  | Header_function _ | Header_variable _ | Header_macro _ -> None

let expect_variable env global slot =
  match global with
  | Header_variable { slot = declared; _ } -> expect_slot declared slot
  | Header_function _ -> disagrees "a function is not a variable"
  | Header_macro _ -> disagrees "a macro is not a variable"
  | Native _ | C_symbol _ -> (
      match import_of env (Import_variable (global, slot)) with
      | Some (Import_variable (_, declared)) -> expect_slot declared slot
      | Some (Import_function _) | None ->
          disagrees "a variable that is not imported")

(* A function of a module can stand for the member of a module type, whose type
   can ask more of a caller and promise less about the result, as in
   `module m : Getter = loose;`. *)
let expect_function env global signature =
  match import_of env (Import_function (global, signature)) with
  | Some (Import_function (_, declared)) ->
      if not (Core_type.is_subsignature declared signature) then
        expect (Function_pointer declared) (Function_pointer signature)
  | Some (Import_variable _) | None ->
      disagrees "a function that is not imported"

(* Locals *)

let expect_declared env ({ index; slot; kind } : local) =
  match Indices.find_opt index env.locals with
  | None -> disagrees "a local that is not in scope"
  | Some declared ->
      expect_slot declared.slot slot;
      if declared.kind <> kind then
        disagrees "a local that is declared differently"

(* It must have a value on every way to here. Whether a variable has one is for
   [Check], so none is ever in [unset]. *)
let expect_set env ({ index; _ } as local : local) =
  expect_declared env local;
  if Indices.mem index env.unset then
    disagrees "a temporary that may have no value"

let declare env ({ index; _ } as local : local) =
  if Indices.mem index env.locals then
    disagrees "a local that is declared twice";
  { env with locals = Indices.add index local env.locals }

let declare_unset env ({ index; kind; _ } as local : local) =
  let env = declare env local in
  match kind with
  | Variable _ -> env
  | Temporary -> { env with unset = Indices.add index No_value env.unset }

(* Gives a whole local its value. *)
let set env ({ index; kind; _ } as local : local) =
  expect_declared env local;
  match (kind, Indices.find_opt index env.unset) with
  | Variable _, _ -> env
  | Temporary, Some No_value ->
      { env with unset = Indices.remove index env.unset }
  | Temporary, (Some Maybe_value | None) ->
      disagrees "a temporary that may already have a value"

(* Places *)

let expect_index env expect_ty = function
  | Index_local ({ slot; _ } as local) ->
      expect_set env local;
      expect_ty slot.ty
  | Index_constant { ty; _ } -> expect_ty (Integer ty)

(* A step from a place that holds an [outer]. *)
let projection env outer = function
  | Deref -> expect_pointee outer
  | Deref_element index ->
      expect_pointee outer;
      expect_value env.subject (Core_type.pointee outer).ty;
      expect_index env expect_integer index
  | Member { member; slot } -> expect_member env outer member slot
  | Tag ty ->
      let tag, _ = cases env outer in
      expect (Integer tag) (Integer ty)
  | Element index -> (
      expect_index env (expect size) index;
      match outer with
      | Array _ -> ()
      | ( Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
        | Adt _ | Abstract _ | Slice _ ) as ty ->
          expect_kind "an array" ty)

let root env = function
  | Local local -> expect_set env local
  | Global { global; slot } -> expect_variable env global slot

(* [Core_type] gives a part the alignment that it has for certain, and this what
   it has in full. Most places have the alignment of their type, and then there is
   no layout to work out. *)
let alignment_of_part env (outer : slot) next (part : slot) =
  let layout () = Core_layout.of_type env.adts part.ty in
  let of_element ~(array : Qualifier.alignment) : Qualifier.alignment =
    match array with
    | Own -> Own
    | Less _ | More _ -> Layout.alignment_of_element ~array (layout ())
  in
  match next with
  | Deref -> part.alignment
  | Element _ -> of_element ~array:outer.alignment
  | Deref_element _ -> of_element ~array:(Core_type.pointee outer.ty).alignment
  | Tag _ | Member _ -> (
      let declared : Qualifier.alignment =
        match next with Member { slot; _ } -> slot.alignment | _ -> Own
      in
      match outer.alignment with
      | Own | More _ -> declared
      | Less _ as outer ->
          Layout.alignment_of_member ~outer ~declared (layout ()))

let projected env outer projections : slot =
  let step outer next =
    projection env outer.ty next;
    let part = Core_type.of_projection outer next in
    { part with alignment = alignment_of_part env outer next part }
  in
  List.fold ~init:outer step projections

let place env ({ root = from; projections } as p) : slot =
  within Core_text.pp_place p (fun () ->
      root env from;
      projected env (Core_type.of_root from) projections)

let expect_address projections =
  if Core_type.is_bit_field projections then
    disagrees "a bit-field has no address"

(* Whether it is a temporary or a part of one: `%8` and `%8[0]`, but not `*%8`,
   which is where the pointer in it leads. *)
let is_in_temporary { root; projections } =
  match root with
  | Local { kind = Temporary; _ } ->
      not (List.exists Core_type.is_through_pointer projections)
  | Local { kind = Variable _; _ } | Global _ -> false

(* [declared] is the slot that an [Address_of] has for the place [found]. It can
   promise less than is so, and not more. *)
let expect_pointed_to (declared : slot) (found : slot) =
  expect_slot { found with alignment = declared.alignment } declared;
  if not (Qualifier.promises ~from:found.alignment ~into:declared.alignment)
  then
    disagrees
      "expected a place for `%a`, found one for `%a`, which is less aligned"
      Core_text.pp_slot declared Core_text.pp_slot found

let address_of env ({ projections; _ } as p) slot =
  expect_address projections;
  if is_in_temporary p then disagrees "a temporary has no address";
  place env p |> expect_pointed_to slot

(* Values *)

let constant env = function
  | Integer_value _ | Floating_value _ | Bool_value _ | Text _ -> ()
  | Align_of { ty; _ } -> expect_value env.subject ty
  | Function { global = (Native _ | C_symbol _) as global; signature } ->
      expect_function env global signature
  | Function { global = Header_variable _; _ } ->
      disagrees "a variable is not a function"
  | Function { global = Header_function _; _ } -> ()
  | Function { global = Header_macro _; _ } ->
      disagrees "a macro has no address"
  | Null ty -> expect_pointer ty
  | Zero ty -> expect_aggregate ty

let aggregate env part = function
  | Make_struct (ty, values) ->
      let values = Iarray.of_list (List.map part values) in
      iter_pairs ~what:"members" expect_in_member (members env ty) values
  | Make_union { id; member; value } ->
      expect_member_of (expect_union env id) member (part value)
  | Make_case { id; case; tag; payload } ->
      expect_case env (Adt id) case ~tag ~payload ~check:(fun ty value ->
          expect ty (part value))
  | Make_array { element; values } ->
      Iarray.iter (fun value -> expect element (part value)) values

let cast ~from ~into =
  if not (is_castable ~from ~into) then
    disagrees "cannot cast `%a` to `%a`" Core_text.pp_ty from Core_text.pp_ty
      into

(* What has a value has a size. *)
let sized { subject; _ } ty =
  expect_value subject ty;
  ty

let operand env e : ty =
  within Core_text.pp_operand e (fun () ->
      match e with
      | Constant value ->
          constant env value;
          sized env (Core_type.of_operand e)
      | Load from ->
          (match (place env from).access.volatility with
          | Stable -> ()
          | Volatile -> disagrees "a plain read of what is `volatile`");
          sized env (Core_type.of_operand e))

(* The count of a shift can have any integer type. *)
let arith env op ty lhs rhs =
  expect (Integer (Integer.promoted ty)) (Integer ty);
  expect (Integer ty) (operand env lhs);
  let rhs = operand env rhs in
  match (op : Operator.arith) with
  | Shl | Shr -> expect_integer rhs
  | Add | Sub | Mul | Div | Rem | Bit_and | Bit_xor | Bit_or ->
      expect (Integer ty) rhs

(* Compares the types of the operands with each other and with the type that the
   rvalue has in it. Of `a + 1`, computed as an `int`, both must be an `int`. *)
let parts_of_rvalue env = function
  | Use value -> ignore (operand env value)
  | Address_of { place; slot } -> address_of env place slot
  | Aggregate parts -> aggregate env (operand env) parts
  | Check_bound { ty; value; limit; _ } ->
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
  | Floating_negate (ty, value) -> expect (Floating ty) (operand env value)
  | Compare (_, a, b) ->
      let a = operand env a in
      expect_comparable a;
      expect a (operand env b)
  | Not value -> expect Bool (operand env value)

let rvalue env e : ty =
  within Core_text.pp_rvalue e (fun () ->
      parts_of_rvalue env e;
      sized env (Core_type.of_rvalue e))

(* The values of variables *)

(* Whether it leads to a part that is known before the program starts, as in
   `int* p = &s.xs[1];`. *)
let is_constant_step = function
  | Member _ | Element (Index_constant _) -> true
  | Element (Index_local _) | Deref | Tag _ | Deref_element _ -> false

let rec is_address_of_variable : static -> bool = function
  | Address_of { root; projections; slot = _ } ->
      is_variable root && List.for_all is_constant_step projections
  | Cast (_, pointer) -> is_address_of_variable pointer
  | Constant _ | Aggregate _ -> false

and is_variable = function
  | Variable _ -> true
  | Variable_at pointer -> is_address_of_variable pointer

let expect_address_of_variable e =
  if not (is_address_of_variable e) then
    disagrees "expected the address of a variable"

let rec static env (e : static) : ty =
  within Core_text.pp_static e (fun () ->
      (match e with
      | Constant value -> constant env value
      | Address_of { root; projections; slot } ->
          expect_address projections;
          expect_address_of_variable e;
          projected env (static_root env root) projections
          |> expect_pointed_to slot
      | Cast (into, value) ->
          let from = static env value in
          if not (is_pointer into) then disagrees "expected a cast to a pointer";
          cast ~from ~into
      | Aggregate parts -> aggregate env (static env) parts);
      sized env (Core_type.of_static e))

and static_root env = function
  | Variable { global; slot } ->
      expect_variable env global slot;
      slot
  | Variable_at pointer ->
      let pointer = static env pointer in
      expect_pointee pointer;
      Core_type.pointee pointer

(* Statements *)

type extra = Allowed | Not_allowed

(* A value is never `restrict`, as a copy of a `restrict` pointer is not, and the
   parameter that it is passed to can be. *)
let rec arguments params args ~extra =
  match (params, args) with
  | param :: params, arg :: args ->
      expect (Core_type.drop_outer_restrict param) arg;
      arguments params args ~extra
  | [], [] -> ()
  | [], _ :: _ -> (
      match extra with
      | Allowed -> ()
      | Not_allowed -> disagrees "too many arguments")
  | _ :: _, [] -> disagrees "too few arguments"

(* The type of the value that it is given. *)
let parameter env ({ slot = { ty; _ }; _ } : local) =
  sized env (Core_type.drop_outer_restrict ty)

let declared env ({ slot = { access; _ }; _ } as local : local) =
  (match access.constness with
  | Mutable -> ()
  | Const -> disagrees "a local that is `const` and not a parameter");
  parameter env local

(* A local can get its first value from an assignment, also if its type has a
   `const` member. *)
let is_mutable_local = function
  | {
      root = Local { slot = { access = { constness; _ }; _ }; _ };
      projections = [];
    } -> (
      match constness with Mutable -> true | Const -> false)
  | { root = Local _ | Global _; _ } -> false

(* What is assigned to: its type, and what is known after that. *)
let assigned env target volatility =
  let env, ({ ty; access; _ } as slot) =
    match target with
    | { root = Local local; projections = [] } ->
        (within Core_text.pp_place target (fun () -> set env local), local.slot)
    | target ->
        if is_in_temporary target then
          disagrees "an assignment to a part of a temporary";
        (env, place env target)
  in
  if not (is_mutable_local target || env.is_assignable slot) then
    disagrees "assignment to what is `const`: `%a`" Core_text.pp_slot slot;
  (match (access.volatility, (volatility : Qualifier.volatility)) with
  | Stable, Stable | Volatile, Volatile -> ()
  | Volatile, Stable -> disagrees "a plain assignment to what is `volatile`"
  | Stable, Volatile -> disagrees "expected a `volatile` place");
  (env, Core_type.drop_outer_restrict ty)

let read_volatile env source =
  let { ty; access; _ } = place env source in
  match access.volatility with
  | Volatile -> Core_type.drop_outer_restrict ty
  | Stable -> disagrees "expected a `volatile` place"

let expect_result env ty =
  match declared env ty with
  | Void -> disagrees "the result is a `void`"
  | ( Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ | Adt _
    | Abstract _ | Array _ | Slice _ ) as ty ->
      ty

(* A macro is no value, but it can be called. *)
let called env = function
  | Constant (Function { global = Header_macro _; signature }) -> (
      match signature with
      | { params; is_variadic = false; _ } when Iarray.length params = 0 ->
          Function_pointer signature
      | _ -> disagrees "a macro with parameters")
  | (Constant _ | Load _) as pointer -> operand env pointer

let call env result callee args =
  let result = Option.map (expect_result env) result in
  let args = List.map (operand env) args in
  match called env callee with
  | Function_pointer { params; result = gives; is_variadic } ->
      let extra = if is_variadic then Allowed else Not_allowed in
      arguments (Iarray.to_list params) args ~extra;
      Option.iter (expect gives) result
  | ( Integer _ | Floating _ | Bool | Pointer _ | Void | Adt _ | Abstract _
    | Array _ | Slice _ ) as ty ->
      expect_kind "a pointer to a function" ty

(* What is known after statements.

   A temporary must have a value on every path to where it is read. This is how
   that is found for Core with a mistake, in a function with a parameter `a`:

   {v
                                       unset after it
     int %9;                           %9: No_value
     if (a) {
       %9 = 1;                         nothing, on this side
     } else {}                         %9: No_value, on this side
                                       %9: Maybe_value, once they are joined
     return %9;                        error: a temporary that may have no value
   v}

   A [Break] leaves the statements in the middle, so what is known there is kept
   in [leaves] under its label, until the block with that label ends:

   {v
     l1: {
       if (a) { break l1; }            leaves: l1 -> %9: No_value
       %9 = 1;                         the end is reached with nothing unset
     }                                 [labeled] joins the two: Maybe_value
     return %9;                        the same error
   v} *)
type flow = {
  after : env;
  falls_through : bool;  (** whether the end is reached *)
  leaves : unset Indices.t Indices.t;
      (** what can have no value at a [Break], for each label *)
}

let goes_on after = { after; falls_through = true; leaves = Indices.empty }
let stops after = { after; falls_through = false; leaves = Indices.empty }

(* What can have no value where two paths meet. What is not in a map surely has
   one, so [No_value] with nothing is [Maybe_value]. *)
let join =
  Indices.merge (fun _ a b ->
      match (a, b) with
      | None, None -> None
      | Some No_value, Some No_value -> Some No_value
      | Some (No_value | Maybe_value), _ | _, Some (No_value | Maybe_value) ->
          Some Maybe_value)

let join_leaves = Indices.union (fun _ a b -> Some (join a b))

(* Adds a path that jumps from here to the end of what [label] names. *)
let leave (Label label) env leaves =
  join_leaves leaves (Indices.singleton label env.unset)

(* After either of two ways to go on. One that does not get to its end, as after
   a `return`, says nothing about what is known there. *)
let either a b =
  let after =
    match (a.falls_through, b.falls_through) with
    | true, false -> a.after
    | false, true -> b.after
    | true, true | false, false ->
        { a.after with unset = join a.after.unset b.after.unset }
  in
  {
    after;
    falls_through = a.falls_through || b.falls_through;
    leaves = join_leaves a.leaves b.leaves;
  }

(* After a block, given the [flow] in it and the [env] in front of it. Its end
   is reached from its last statement, and from each [Break] out of it. *)
let labeled env (Label label) flow =
  let inside = { flow with leaves = Indices.remove label flow.leaves } in
  match Indices.find_opt label flow.leaves with
  | None -> inside
  | Some unset -> either inside (goes_on { env with unset })

(* A temporary from outside of a loop gets no value in it, as that would happen
   again on the next iteration. With [Maybe_value], [set] rejects it. *)
let in_loop env =
  { env with unset = Indices.map (fun _ -> Maybe_value) env.unset }

(* A loop is only left with a [Break], so with no [Break] to its label nothing
   after it is reached. No temporary from outside got a value in it, so what is
   known after it is what was known in front of it. *)
let after_loop env (Label label) { leaves; _ } =
  {
    after = env;
    falls_through = Indices.mem label leaves;
    leaves = Indices.remove label leaves |> Indices.map (fun _ -> env.unset);
  }

(* A `switch` only jumps, so it is one [Break] for each of its labels, and
   nothing goes on after it. *)
let switch env value cases default =
  let ty = operand env value in
  List.concat_map (fun (constants, _) -> constants) cases
  |> List.iter (fun constant -> expect ty (operand env (Constant constant)));
  let leaves =
    List.fold ~init:Indices.empty
      (fun leaves label -> leave label env leaves)
      (default :: List.map (fun (_, label) -> label) cases)
  in
  { (stops env) with leaves }

let within_stmt s f = within Core_text.pp_stmt s f

(* [stmt env s] checks [s] and gives what is known after it. A local that it
   declares is in scope only then, so `int %3 = %3;` is a mistake. *)
let rec stmt env ({ kind; _ } as s) =
  match kind with
  | Declare (local, None) ->
      within_stmt s (fun () ->
          ignore (declared env local);
          goes_on (declare_unset env local))
  | Declare (local, Some value) ->
      within_stmt s (fun () ->
          expect (declared env local) (rvalue env value);
          goes_on (declare env local))
  | Read_volatile (local, source) ->
      within_stmt s (fun () ->
          expect (declared env local) (read_volatile env source);
          goes_on (declare env local))
  | Assign (target, value) ->
      within_stmt s (fun () ->
          let after, ty = assigned env target Stable in
          expect ty (rvalue env value);
          goes_on after)
  | Write_volatile (target, value) ->
      within_stmt s (fun () ->
          let after, ty = assigned env target Volatile in
          expect ty (operand env value);
          goes_on after)
  | Call { result; callee; args } ->
      within_stmt s (fun () ->
          call env result callee args;
          Option.fold ~none:env ~some:(declare env) result |> goes_on)
  | If { condition; then_; else_ } ->
      within Core_text.pp_operand condition (fun () ->
          expect Bool (operand env condition));
      either (scope env then_) (scope env else_)
  | Loop { label; body } -> scope (in_loop env) body |> after_loop env label
  | Labeled (label, body) -> scope env body |> labeled env label
  | Block body -> scope env body
  | Switch { value; cases; default } -> switch env value cases default
  | Return value ->
      within_stmt s (fun () -> expect env.result (operand env value));
      stops env
  | Break label -> { (stops env) with leaves = leave label env Indices.empty }
  | Fail _ -> stops env

(* What is never reached is checked too, but nothing leaves from there. *)
and stmts env body =
  List.fold ~init:(goes_on env)
    (fun { after; falls_through; leaves } s ->
      let next = stmt after s in
      {
        after = next.after;
        falls_through = falls_through && next.falls_through;
        leaves =
          (if falls_through then join_leaves leaves next.leaves else leaves);
      })
    body

(* What is declared in the statements is not in scope after them. What is known
   of a temporary from outside of them stays. *)
and scope env body =
  let ({ after; _ } as flow) = stmts env body in
  { flow with after = { after with locals = env.locals } }

(* The type of the function must be a subtype of each that it is imported with, as
   every other module calls it with one of those. *)
let function_ env ({ symbol; params; result; body; _ } : fn) =
  List.iter (fun param -> ignore (parameter env param)) params;
  let params_of_type = List.map (fun ({ slot; _ } : local) -> slot.ty) params in
  let defined : signature =
    { params = Iarray.of_list params_of_type; result; is_variadic = false }
  in
  let fits = function
    | Import_function (_, imported) ->
        if not (Core_type.is_subsignature defined imported) then
          expect (Function_pointer imported) (Function_pointer defined)
    | Import_variable _ -> ()
  in
  Symbol.Map.find_opt symbol env.imports.native
  |> Option.value ~default:[] |> List.iter fits;
  let env = List.fold ~init:{ env with result } declare params in
  ignore (stmts env body)

let variable env ({ symbol; slot; value; _ } : variable) =
  expect_variable env (Native symbol) slot;
  expect (Core_type.drop_outer_restrict slot.ty) (static env value)

(* Puts the name of what is checked in front of the error, as `f#0`. *)
let definition pp name check =
  let located reason =
    raise (Found (Format.asprintf "%a: %s" pp name reason))
  in
  match check () with
  | () -> ()
  | exception (Disagrees reason | Found reason) -> located reason

(* What a functor's body has of its own and of its parameters is in no module.
   After `module a = cell(int_ord);`, [Mono.Instance] has put something in the
   place of each `elem::Key` and `elem::compare`, and one that it forgot is found
   here, wherever it is: also behind a pointer, where no size is needed. So it is
   with what the body applies, as `sorted(elem)`. *)
let expect_outside_functor pp name owner =
  let is_applied_there =
    Symbol.Owner.application owner
    |> Option.exists Symbol.Application.is_in_functor
  in
  if is_in_functor owner || is_applied_there then
    disagrees "`%a` is only in the body of a functor" pp name

let expect_global_outside_functor = function
  | Native symbol ->
      expect_outside_functor Symbol.pp symbol (Symbol.owner symbol)
  | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ -> ()

let expect_adt_outside_functor id =
  expect_outside_functor Core_text.pp_ty (Adt id) (Body_id.owner id)

(* It changes nothing. [Core_map] asks it about each name in what it goes
   through, and it raises for one of a functor. *)
let outside_functor : Core_map.mapper =
  {
    abstract =
      (fun symbol ->
        expect_outside_functor Symbol.pp symbol (Symbol.owner symbol);
        Core_type.unqualified (Abstract symbol));
    body =
      (fun id ->
        expect_adt_outside_functor id;
        id);
    global =
      (fun global ->
        expect_global_outside_functor global;
        global);
    constant = Fun.id;
  }

let all_outside_functor { adts; imports; variables; functions; _ } =
  Body_id.Map.iter
    (fun id adt ->
      definition Core_text.pp_ty (Adt id) (fun () ->
          expect_adt_outside_functor id;
          ignore (Core_map.adt outside_functor adt)))
    adts;
  List.iter
    (fun import ->
      definition Format.pp_print_string "an import" (fun () ->
          ignore (Core_map.import outside_functor import)))
    imports;
  List.iter
    (fun (v : variable) ->
      definition Symbol.pp v.symbol (fun () ->
          expect_global_outside_functor (Native v.symbol);
          ignore (Core_map.variable outside_functor v)))
    variables;
  List.iter
    (fun (f : fn) ->
      definition Symbol.pp f.symbol (fun () ->
          expect_global_outside_functor (Native f.symbol);
          ignore (Core_map.fn outside_functor f)))
    functions

let run subject ({ adts; imports; variables; functions; _ } as core) =
  let env =
    {
      subject;
      adts;
      is_assignable = Core_type.is_assignable adts;
      imports = by_global imports;
      result = Void;
      locals = Indices.empty;
      unset = Indices.empty;
    }
  in
  match
    (match subject with
    | Module -> all_outside_functor core
    | Functor_body -> ());
    List.iter
      (fun (v : variable) ->
        definition Symbol.pp v.symbol (fun () -> variable env v))
      variables;
    List.iter
      (fun (f : fn) ->
        definition Symbol.pp f.symbol (fun () -> function_ env f))
      functions
  with
  | () -> Ok ()
  | exception Found reason -> Error reason
