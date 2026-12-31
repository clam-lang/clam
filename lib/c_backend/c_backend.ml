open Core

(* Names

   Every name made here starts with `clam_`, so none is a C keyword or a C
   symbol the program uses. For

   {v
   extern int abs(int n);
   type Pair = struct { int a; int b; };

   int limit = 3;

   int[2] f(Pair p, const char[] name) {
       int count = abs(p.a);
       return { count, limit };
   }
   v}

   in `names.clm`, they are

   {v
   abs                 clam_extern_abs
   Pair                struct clam_names_a8998c31_Pair
   its members a, b    clam_0, clam_1
   limit               clam_names_a8998c31_limit
   int[2]              struct clam_array2_int
   const char[]        struct clam_slice_const_char
   p, name, count      clam_0_p, clam_1_name, clam_2_count
   the result of abs   clam_3_tmp
   v}

   Array and slice types have no module in their names, as they are the same
   types in every module. *)

let pp_hash ppf text =
  Digest.string text |> Digest.to_hex |> String.take 8
  |> Format.pp_print_string ppf

(* The module's path tells apart two modules whose files have one name:
   `a/m.clm` gives `m_2f7768fd`, and `b/m.clm` gives `m_9c1a54d8`. *)
let pp_module ppf id =
  Format.fprintf ppf "%s_%a"
    (C_name.replace_invalid_chars (Symbol.Module_id.name id))
    pp_hash (Symbol.Module_id.text id)

(* What is in a module inside the file, which can also be one that an application
   of a functor makes, has the name of that module. The number says how long the name of that module is, and as no name in Clam starts
   with a digit, `a::b_c` and `a_b::c` have other names than each other, and than
   an `a_b_c` of the file:

   {v
   a::checks          clam_main_fad58de7_1a_checks
   sorted::checks     clam_main_fad58de7_6sorted_checks
   v} *)
let pp_inside ppf name = Format.fprintf ppf "%d%s_" (String.length name) name

let pp_symbol_name ppf symbol =
  Format.fprintf ppf "%a_%a%s" pp_module (Symbol.module_id symbol)
    (Format.pp_print_list ~pp_sep:(fun _ () -> ()) pp_inside)
    (Symbol.Owner.path (Symbol.owner symbol))
    (Symbol.name symbol)

let pp_native ppf symbol = Format.fprintf ppf "clam_%a" pp_symbol_name symbol

(* A struct in the body of a functor is another one for other arguments, so it has
   the functor's name and a hash of the arguments:

   {v
   the Cell of cell(int_ord)     struct clam_coll_9c1a54d8_4cell_5d41402a_Cell
   v}

   A functor that is in a module has the names of both: `small::cell` is
   [5small4cell]. *)
let pp_application ppf ({ functor_; _ } as application : Symbol.Application.t) =
  Format.fprintf ppf "%a%a_"
    (Format.pp_print_list ~pp_sep:(fun _ () -> ()) pp_inside)
    (Symbol.Application.path_in_body functor_)
    pp_hash
    (Symbol.Application.arguments_text application)

let pp_segment ppf : Symbol.Application.segment -> unit = function
  | Name name -> pp_inside ppf name
  | Applied application -> pp_application ppf application

(* `Tags` only numbers the structs of one name in one module, so the path to the
   module is a part of the name:

   {v
   Cell            struct clam_main_fad58de7_Cell
   counter::Cell   struct clam_main_fad58de7_7counter_Cell
   v} *)
let pp_adt_name tags ppf id =
  let { Tags.name; _ } = Tags.find id tags in
  Format.fprintf ppf "%a_%a%s" pp_module
    (Symbol.Body_id.module_id id)
    (Format.pp_print_list ~pp_sep:(fun _ () -> ()) pp_segment)
    (Symbol.Owner.segments (Symbol.Body_id.owner id))
    name

let kind_text tags id =
  let { Tags.kind; _ } = Tags.find id tags in
  match kind with
  | Struct -> "struct"
  | Union -> "union"
  | Enum_union -> "enum_union"

let pp_local ppf ({ index; kind; _ } : local) =
  let name =
    match kind with
    | Variable (Some name) -> name
    | Variable None | Temporary -> "tmp"
  in
  Format.fprintf ppf "clam_%d_%s" index name

let pp_label ppf (Label index) = Format.fprintf ppf "clam_end_%d" index
let pp_member ppf ({ index; _ } : member) = Format.fprintf ppf "clam_%d" index

(* `Mono` has put what each one is in its place. *)
let no_abstract_type symbol =
  Format.kasprintf failwith "the abstract type `%a` in the C" Symbol.pp symbol

(* The helpers for each type are defined in [Prelude]. *)
let helper_suffix : Integer.t -> string = function
  | Plain_char _ -> "char"
  | Ranked (Char, Signed) -> "schar"
  | Ranked (Char, Unsigned) -> "uchar"
  | Ranked (Short, Signed) -> "short"
  | Ranked (Short, Unsigned) -> "ushort"
  | Ranked (Int, Signed) -> "int"
  | Ranked (Int, Unsigned) -> "uint"
  | Ranked (Long, Signed) -> "long"
  | Ranked (Long, Unsigned) -> "ulong"
  | Ranked (Long_long, Signed) -> "llong"
  | Ranked (Long_long, Unsigned) -> "ullong"

(* Part of the names of array and slice types, which are alike in every module.
   Each kind of type starts in its own way, so no two types have one name:

   {v
   int[][]                       slice_slice_int
   const int*[2]                 array2_to_const_int
   int(int, bool)*[2]            array2_function2_int_int_bool
   v}

   A function has the number of its parameters, then its result and then the
   parameters. A `v` after the number is for a variadic one. *)
let rec pp_tag tags ppf = function
  | Integer ty -> Format.pp_print_string ppf (helper_suffix ty)
  | Floating (Long_double _) -> Format.pp_print_string ppf "ldouble"
  | Floating ((Float | Double) as ty) -> Floating.pp ppf ty
  | Bool -> Format.pp_print_string ppf "bool"
  | Void -> Format.pp_print_string ppf "void"
  | Function_pointer { params; result; is_variadic } ->
      Format.fprintf ppf "function%d%s_%a" (Iarray.length params)
        (if is_variadic then "v" else "")
        (pp_tag tags) result;
      Iarray.iter (Format.fprintf ppf "_%a" (pp_tag tags)) params
  | Pointer _ as ty ->
      Format.fprintf ppf "to_%a" (pp_slot_tag tags) (Core_type.pointee ty)
  | Adt id ->
      Format.fprintf ppf "%s_%a" (kind_text tags id) (pp_adt_name tags) id
  | Abstract symbol -> no_abstract_type symbol
  | Array { element; length } ->
      Format.fprintf ppf "array%d_%a" length (pp_tag tags) element
  | Slice _ as ty ->
      Format.fprintf ppf "slice_%a" (pp_slot_tag tags)
        (Core_type.slice_element ty)

and pp_slot_tag tags ppf slot =
  let pp_text ppf text =
    String.split_on_char ' ' text |> List.iter (Format.fprintf ppf "%s_")
  in
  Core_type.qualifiers slot |> Qualifier.qualifiers_text
  |> Format.pp_print_option pp_text ppf;
  pp_tag tags ppf (Core_type.drop_outer_restrict slot.ty)

let c_adt tags id : C_ast.ty =
  let { Tags.kind; _ } = Tags.find id tags in
  let name = Format.asprintf "clam_%a" (pp_adt_name tags) id in
  match kind with Struct | Enum_union -> Struct name | Union -> Union name

(* What every pointer to a function is, in `clam.h`. *)
let c_function : C_ast.ty = Typedef "clam_function"

(* `restrict` is only on a parameter. It is a promise about the block that a
   variable is in, and a block here can have more in it than in the source. It is
   always allowed to leave it out. *)
let qualified access ty : C_ast.ty =
  Qualified ({ access; aliasing = May_alias }, ty)

let rec c_ty tags : ty -> C_ast.ty = function
  | Integer ty -> Integer ty
  | Floating ty -> Floating ty
  | Bool -> Bool
  | Void -> Struct "clam_void"
  | Pointer { pointee; access; _ } ->
      Pointer (qualified access (c_result tags pointee))
  | Function_pointer _ -> c_function
  | Adt id -> c_adt tags id
  | Abstract symbol -> no_abstract_type symbol
  | (Array _ | Slice _) as ty ->
      Struct
        (Format.asprintf "clam_%a" (pp_tag tags)
           (Core_type.drop_outer_restrict ty))

(* What a function gives, or a pointer points to. Only there is `void` a type of
   C, and elsewhere it is the empty struct `clam_void`. *)
and c_result tags : ty -> C_ast.ty = function
  | Void -> Void
  | ( Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ | Adt _
    | Abstract _ | Array _ | Slice _ ) as ty ->
      c_ty tags ty

let c_slot tags ({ ty; access } : slot) = qualified access (c_ty tags ty)
let pp_ty tags ppf ty = C_print.pp_ty ppf (c_ty tags ty)
let pp_slot tags ppf slot = C_print.pp_ty ppf (c_slot tags slot)
let pp_result tags ppf result = C_print.pp_ty ppf (c_result tags result)

(* Short names for what is built most. *)

let address e : C_ast.expr = Unary (Address, e)
let deref e : C_ast.expr = Unary (Deref, e)
let cast ty e : C_ast.expr = Cast (ty, e)
let call name args : C_ast.expr = Call (Name name, args)
let int value : C_ast.expr = Integer_literal (Integer.int, Z.of_int value)
let init_item init : C_ast.init_item = { designator = None; init }
let value e = init_item (C_ast.Value e)

let member e member : C_ast.expr =
  Member (e, Format.asprintf "%a" pp_member member)

let designated member init : C_ast.init_item =
  { designator = Some (Format.asprintf "%a" pp_member member); init }

(* Values

   An array or a pointer has another type here than in the header, so a variable
   is seen as one of the type it has here: its address is cast to a pointer to
   that type, which is then followed. *)
let global tags import : C_ast.expr =
  match Core_type.imported import with
  | Native symbol -> Name (Format.asprintf "%a" pp_native symbol)
  | C_symbol name -> Name (Format.asprintf "clam_extern_%s" name)
  | Header_function { name; _ } | Header_macro name -> Header_name name
  | Header_variable { name; slot } ->
      Header_name name |> address |> cast (Pointer (c_slot tags slot)) |> deref

let pp_global tags ppf import = C_print.pp_expr ppf (global tags import)
let function_ tags f signature = global tags (Import_function (f, signature))
let variable tags v slot = global tags (Import_variable (v, slot))

let pp_symbol ppf = function
  | C_symbol name -> Format.fprintf ppf " CLAM_SYMBOL(\"%s\")" name
  | Native _ | Header_function _ | Header_variable _ | Header_macro _ -> ()

let failure_text = function
  | No_enumerator -> "no enumerator has the value of the operand of `#to_enum`"
  | No_case -> "the `switch` has no case for the value of its enum"

let text element units =
  let text : C_ast.text =
    match Integer.width element with
    | 8 ->
        Bytes
          (String.init (Iarray.length units) (fun index ->
               Char.chr (Iarray.get units index)))
    | 16 -> Units { prefix = "u"; units }
    | 32 -> Units { prefix = "U"; units }
    | _ -> failwith "a character of another width"
  in
  cast (Pointer (qualified Qualifier.read_only (Integer element))) (Text text)

(* The tag and the payload of an enum union. *)
let case_items (case : member) tag payload : C_ast.init_item list =
  let index : C_ast.expr = Integer_literal (tag, Z.of_int case.index) in
  { designator = Some "clam_tag"; init = Value index }
  :: [ designated case payload ]

let constant tags : constant -> C_ast.expr = function
  | Bool_value b -> Bool_literal b
  | Integer_value { ty; value } -> Integer_literal (ty, value)
  | Floating_value { ty; value } -> Floating_literal (ty, value)
  | Null _ -> cast (Pointer Void) (int 0)
  | Function { global = f; signature } ->
      cast c_function (function_ tags f signature)
  | Text { element; units } -> text element units
  | Zero ty -> Compound (c_ty tags ty, [])
  | Align_of ty -> Alignof (c_ty tags ty)

let pp_constant tags ppf value = C_print.pp_expr ppf (constant tags value)

(* Whether an operator is C's own, or a function in `clam.h` that also makes the
   check. *)
type spelling = Infix | Helper of string

let spelling : Operator.arith -> spelling = function
  | Add -> Helper "clam_add"
  | Sub -> Helper "clam_sub"
  | Mul -> Helper "clam_mul"
  | Div -> Helper "clam_div"
  | Rem -> Helper "clam_rem"
  | Shl -> Helper "clam_shl"
  | Shr -> Helper "clam_shr"
  | Bit_and | Bit_xor | Bit_or -> Infix

(* The helper of a shift takes any count as an `unsigned long long`. *)
let right_operand (op : Operator.arith) rhs =
  match op with
  | Shl | Shr -> cast (Integer (Ranked (Long_long, Unsigned))) rhs
  | Add | Sub | Mul | Div | Rem | Bit_and | Bit_xor | Bit_or -> rhs

let bound_helper = function
  | Index -> "clam_index"
  | Slice_end -> "clam_slice_end"
  | Slice_start -> "clam_slice_start"

let sign_suffix ty =
  match Integer.sign ty with Signed -> "signed" | Unsigned -> "unsigned"

let helper name suffix = call (Format.asprintf "%s_%s" name suffix)

(* What the C of a function needs to know: the tags of the structs, and the C
   variable with the name of the file that the function is from. *)
type context = { tags : Tags.t; file : string; jumped_to : Jumped_to.t }

(* The last arguments of a helper that makes a check. *)
let position { file; _ } ({ line; column } : position) : C_ast.expr list =
  [ Name file; int line; int column ]

(* C reads a bit-field as an `int` if that has its values, and as a type of its
   own if not. *)
let read (member : member) ty e =
  match ty with
  | Integer ty when member.is_bit_field -> cast (Integer ty) e
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Adt _ | Abstract _ | Array _ | Slice _ ->
      e

(* What is read from a place, of which [at] is the C. *)
let rec load at = function
  | [] -> at
  | [ Member { member; slot } ] -> read member slot.ty at
  | _ :: rest -> load at rest

(* The checks are made in the widest type of the operand's sign. *)
let in_range context ty { Integer.from = min; to_ = max } value ~at =
  let widest sign value : C_ast.expr =
    Integer_literal (Ranked (Long_long, sign), value)
  in
  let limits =
    match Integer.sign ty with
    | Signed -> [ widest Signed min; widest Unsigned max ]
    | Unsigned -> [ widest Unsigned max ]
  in
  helper "clam_stored" (sign_suffix ty) ((value :: limits) @ position context at)
  |> cast (Integer ty)

(* The checks of a `float` are made as a `double`, which has its values. *)
let to_integer context ~from into value ~at =
  let from, name =
    match (from : Floating.t) with
    | Float | Double -> (Floating.Double, "clam_to_integer")
    | Long_double _ -> (from, "clam_to_integer_long")
  in
  let { Floating.greater_than; less_than } = Floating.truncatable into ~from in
  let limit value : C_ast.expr = Floating_literal (from, value) in
  helper name (sign_suffix into)
    ([ value; limit greater_than; limit less_than ] @ position context at)
  |> cast (Integer into)

(* C has no value to read or write through a `void*`. *)
let typed_pointer tags ty e =
  let ({ ty; _ } as pointee) = Core_type.pointee ty in
  match ty with
  | Void -> cast (Pointer (c_slot tags pointee)) e
  | Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ | Adt _
  | Abstract _ | Array _ | Slice _ ->
      e

let local at : C_ast.expr = Name (Format.asprintf "%a" pp_local at)

let root tags = function
  | Local at -> local at
  | Global { global; slot } -> variable tags global slot

let index : index -> C_ast.expr = function
  | Index_local at -> local at
  | Index_constant { ty; value } -> Integer_literal (ty, value)

(* C makes these itself, and only if no qualifier is lost. So there is no cast in
   the C from `int*` to `const int*` or to `void*`. If there was one everywhere,
   C could not say that a `const` is lost by mistake. *)
let is_implicit ~from ~into =
  match (from, into) with
  | Pointer from, Pointer into ->
      (into.pointee = Void
      || Core_type.drop_outer_restrict into.pointee
         = Core_type.drop_outer_restrict from.pointee)
      && Qualifier.both_access from.access into.access = into.access
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
      | Adt _ | Abstract _ | Array _ | Slice _ ),
      _ ) ->
      false

(* The step from [e], which has the type [ty]. *)
let projection tags ty e : projection -> C_ast.expr = function
  | Deref -> deref (typed_pointer tags ty e)
  | Member { member = m; _ } -> member e m
  | Tag _ -> Member (e, "clam_tag")
  | Element at -> Index (Member (e, "clam_0"), index at)
  | Deref_element at -> Index (e, index at)

(* A place so far, as the projections are followed one after another. For the text
   of Core `a.ptr[%2]`, where `a` is an `int[]`:

   {v
   root a              int[]    clam_0_a
   Member ptr          int*     clam_0_a.clam_0
   Deref_element %2    int      clam_0_a.clam_0[clam_2_tmp]
   v}

   The type is needed for the next step: a `void*` is cast before it is
   followed. *)
type typed_place = { slot : slot; e : C_ast.expr }

let project tags { slot; e } next =
  {
    slot = Core_type.of_projection slot next;
    e = projection tags slot.ty e next;
  }

let start tags from = { slot = Core_type.of_root from; e = root tags from }

let projected tags from projections =
  let { e; _ } = List.fold ~init:from (project tags) projections in
  e

let place tags { root; projections } =
  projected tags (start tags root) projections

let operand tags : operand -> C_ast.expr = function
  | Constant value -> constant tags value
  | Load ({ projections; _ } as at) -> load (place tags at) projections

let aggregate tags part : _ aggregate -> C_ast.expr =
  let values_of = List.map (fun e -> value (part e)) in
  function
  | Make_struct (ty, values) -> Compound (c_ty tags ty, values_of values)
  | Make_union { id; member; value } ->
      Compound (c_adt tags id, [ designated member (Value (part value)) ])
  | Make_case { id; case; tag; payload } ->
      Compound (c_adt tags id, case_items case tag (Value (part payload)))
  | Make_array { values; _ } as array ->
      Compound
        ( c_ty tags (Core_type.of_aggregate array),
          [ init_item (Braces (values_of (Iarray.to_list values))) ] )

let rec static tags : static -> C_ast.expr = function
  | Constant value -> constant tags value
  | Address_of { root; projections } ->
      address (projected tags (static_root tags root) projections)
  | Cast (into, value) when is_implicit ~from:(Core_type.of_static value) ~into
    ->
      static tags value
  | Cast (ty, value) -> cast (c_ty tags ty) (static tags value)
  | Aggregate parts -> aggregate tags (static tags) parts

and static_root tags = function
  | Variable { global; slot } -> { slot; e = variable tags global slot }
  | Variable_at pointer ->
      let from =
        {
          slot = Core_type.unqualified (Core_type.of_static pointer);
          e = static tags pointer;
        }
      in
      project tags from Deref

(* One step is one expression of C:

   {v
   Core                        C
   #check_index(i, xs.len)     clam_index_signed(i, len, file, line, column)
   a + 1                       clam_add_int(a, 1, file, line, column)
   a & 1                       (a & 1)
   p!                          clam_present(p, file, line, column), and a cast
   v}

   The operands here are short for their names in C. *)
let rvalue ({ tags; _ } as context) : rvalue -> C_ast.expr =
  let operand = operand tags in
  function
  | Use e -> operand e
  | Address_of at -> address (place tags at)
  | Aggregate parts -> aggregate tags operand parts
  | Check_bound { kind; ty; value; limit; at } ->
      helper (bound_helper kind) (sign_suffix ty)
        ([ operand value; operand limit ] @ position context at)
  | Cast (into, e) when is_implicit ~from:(Core_type.of_operand e) ~into ->
      operand e
  | Cast (ty, e) -> cast (c_ty tags ty) (operand e)
  | Assert_present { ty; pointer; at } ->
      call "clam_present" (operand pointer :: position context at)
      |> cast (c_ty tags ty)
  | Arith { op; ty; lhs; rhs; at } -> (
      let lhs = operand lhs and rhs = operand rhs in
      match spelling op with
      | Infix -> Binary (lhs, Arith op, rhs)
      | Helper name ->
          helper name (helper_suffix ty)
            ([ lhs; right_operand op rhs ] @ position context at))
  | In_range { ty; value; range; at } ->
      in_range context ty range (operand value) ~at
  | Floating_to_integer { from; into; value; at } ->
      to_integer context ~from into (operand value) ~at
  (* C promotes the operand, which gives bits the type does not have. *)
  | Bit_not (ty, e) -> cast (Integer ty) (Unary (Bit_not, operand e))
  | Floating_arith { op; lhs; rhs; _ } ->
      Binary (operand lhs, Floating_arith op, operand rhs)
  | Floating_negate (_, e) -> Unary (Negate, operand e)
  | Compare (op, a, b) -> Binary (operand a, Compare op, operand b)
  | Not e -> Unary (Not, operand e)

(* What a variable starts as. With its type before the braces it would not be a
   constant in C, so [(struct P){1, 2}] is [{1, 2}] here. *)
let rec without_types : C_ast.init -> C_ast.init = function
  | Value (Compound (_, items)) | Braces items ->
      Braces
        (List.map
           (fun (item : C_ast.init_item) ->
             { item with init = without_types item.init })
           items)
  | Value _ as init -> init

let pp_initial tags ppf e =
  C_print.pp_init ppf (without_types (Value (static tags e)))

let pp_operand tags ppf e = C_print.pp_expr ppf (operand tags e)
let pp_rvalue context ppf e = C_print.pp_expr ppf (rvalue context e)
let pp_place tags ppf at = C_print.pp_expr ppf (place tags at)

let pp_params tags ppf { params; is_variadic; result = _ } =
  let rest = if is_variadic then ", ..." else "" in
  Format.fprintf ppf "(%a%s)"
    (C_print.pp_commas (pp_ty tags))
    (Iarray.to_list params) rest

let pp_declaration tags ppf (local : local) =
  Format.fprintf ppf "%a %a" (pp_slot tags) local.slot pp_local local

(* An array is a struct here, so one of `restrict` pointers is not `restrict`. *)
let pp_param tags ppf ({ slot = { ty; access }; _ } as local : local) =
  let slot : C_ast.ty =
    match ty with
    | Pointer { aliasing; _ } -> Qualified ({ access; aliasing }, c_ty tags ty)
    | Integer _ | Floating _ | Bool | Void | Function_pointer _ | Adt _
    | Abstract _ | Array _ | Slice _ ->
        qualified access (c_ty tags ty)
  in
  Format.fprintf ppf "%a %a" C_print.pp_ty slot pp_local local

(* Those after the last parameter are variable arguments. *)
let rec with_types params args =
  match (params, args) with
  | param :: params, arg :: args -> (Some param, arg) :: with_types params args
  | [], args -> List.map (fun arg -> (None, arg)) args
  | _ :: _, [] -> failwith "a call with too few arguments"

(* An argument for a function from a header, whose types are not the ones here. A
   pointer to a struct is of another type there.

   - A pointer is passed as a `void*`. C converts that to any pointer, and only if
     no qualifier is lost.
   - A struct is put in an array of one, and read from there as one of the type
     that [written] has: `struct point` of the header, and not the struct that is
     made from it here. Both have the same layout.
   - A number needs nothing. *)
let header_argument tags (param, e) =
  let e = operand tags e in
  match param with
  | None | Some ((Void | Integer _ | Floating _ | Bool), _) -> e
  | Some (Pointer { access; _ }, _) -> cast (Pointer (qualified access Void)) e
  | Some (Function_pointer _, _) -> cast (Pointer Void) e
  | Some (((Adt _ | Abstract _ | Array _ | Slice _) as ty), written) ->
      Compound (Array (c_ty tags ty, 1), [ value e ])
      |> cast (Pointer (Typeof_header written))
      |> deref

(* A call. What is called decides how:

   {v
   a function from a header    (abs)(clam_1_n)
   a macro from a header       (NEXT)
   a function by its name      clam_m_6f8f5771_first(clam_0_p)
   v}

   A pointer to a function is a `clam_function`, whatever its type in Clam, so it
   is cast to its own type and then called. *)
let called tags callee args : C_ast.expr =
  match callee with
  | Constant
      (Function
         {
           global = Header_function { param_types_in_c; _ } as f;
           signature = { params; _ } as signature;
         }) ->
      let params = Iarray.combine params param_types_in_c |> Iarray.to_list in
      Call
        ( function_ tags f signature,
          List.map (header_argument tags) (with_types params args) )
  | Constant (Function { global = Header_macro _ as macro; signature }) ->
      function_ tags macro signature
  | Constant (Function { global = f; signature }) ->
      Call (function_ tags f signature, List.map (operand tags) args)
  | Constant _ | Load _ ->
      let { params; result; is_variadic } =
        Core_type.signature (Core_type.of_operand callee)
      in
      let ty : C_ast.ty =
        Pointer_to_function
          {
            result = c_result tags result;
            params = Iarray.to_list params |> List.map (c_ty tags);
            is_variadic;
          }
      in
      Call (cast ty (operand tags callee), List.map (operand tags) args)

(* The structs of a header have a type of their own here, as an array in one is
   a value, with the same layout. So a pointer is converted, and a struct is
   read as one of the other type. *)
let convert_header_result tags ty e =
  match ty with
  | Void | Integer _ | Floating _ | Bool -> e
  | Pointer _ | Function_pointer _ -> cast (c_ty tags ty) e
  | Adt _ | Abstract _ | Array _ | Slice _ ->
      Compound (Array (Typeof e, 1), [ value e ])
      |> cast (Pointer (c_ty tags ty))
      |> deref

let fail context failure ~at =
  let text : C_ast.expr = Text (Bytes (failure_text failure)) in
  call "clam_fail" (position context at @ [ text ])

(* Statements

   C can only leave the innermost loop with a `break`, so each [Break] is a `goto`
   to a label after what it leaves. The label is written with an empty statement,
   as `clam_end_2:;`, since there may be nothing after it. One that nothing jumps to
   is left out. *)

let write_break w label = Writer.line w "goto %a;" pp_label label

let write_label { jumped_to; _ } w label =
  if Jumped_to.mem label jumped_to then Writer.line w "%a:;" pp_label label

(* It only jumps, as in Core:

   {v
   switch (clam_0_n)
   {
       case 1: case 2: goto clam_end_2;
       default: goto clam_end_3;
   }
   clam_end_2:;
   return 10;
   clam_end_3:;
   return 20;
   clam_end_1:;
   v} *)
let write_switch tags w value cases default =
  let pp_constants ppf =
    List.iter (Format.fprintf ppf "case %a: " (pp_constant tags))
  in
  let write_case w (constants, label) =
    Writer.line w "%agoto %a;" pp_constants constants pp_label label
  in
  Writer.line w "switch (%a)" (pp_operand tags) value;
  Writer.line w "{";
  List.iter (write_case (Writer.indented w)) cases;
  Writer.line (Writer.indented w) "default: goto %a;" pp_label default;
  Writer.line w "}"

(* A line with the text of a macro in it, which is not ours: `(id(3) + 1u)` has a
   conversion that we would not write. *)
let write_macro_line w format =
  Format.kasprintf (fun line -> Writer.header_lines w [ line ]) format

let write_call tags w (result : local option) callee args =
  let value = called tags callee args in
  let write_line format =
    match callee with
    | Constant (Function { global = Header_macro _; _ }) ->
        write_macro_line w format
    | Constant _ | Load _ -> Writer.line w format
  in
  match (result, callee) with
  | None, _ -> write_line "%a;" C_print.pp_expr value
  | Some ({ slot = { ty; _ }; _ } as local), callee ->
      let value =
        match callee with
        | Constant (Function { global = Header_function _ | Header_macro _; _ })
          ->
            convert_header_result tags ty value
        | Constant _ | Load _ -> value
      in
      write_line "%a = %a;" (pp_declaration tags) local C_print.pp_expr value

let rec write_stmt ({ tags; _ } as context) w ({ kind; span } : stmt) =
  let w = Writer.within_part w span in
  match kind with
  | Declare (local, None) -> Writer.line w "%a;" (pp_declaration tags) local
  (* It can be a macro, whose address is always taken by itself. *)
  | Declare
      ( local,
        Some
          (Address_of { root = Global { global = Header_variable _; _ }; _ } as
           e) ) ->
      write_macro_line w "%a = %a;" (pp_declaration tags) local
        (pp_rvalue context) e
  | Declare (local, Some e) ->
      Writer.line w "%a = %a;" (pp_declaration tags) local (pp_rvalue context) e
  | Assign (place, e) ->
      Writer.line w "%a = %a;" (pp_place tags) place (pp_rvalue context) e
  | Read_volatile (local, from) ->
      Writer.line w "%a = %a;" (pp_declaration tags) local C_print.pp_expr
        (load (place tags from) from.projections)
  | Write_volatile (place, e) ->
      Writer.line w "%a = %a;" (pp_place tags) place (pp_operand tags) e
  | Call { result; callee; args } -> write_call tags w result callee args
  | If { condition; then_; else_ } ->
      Writer.line w "if (%a)" (pp_operand tags) condition;
      write_block context w then_;
      write_else context w else_
  | Loop { label; body } ->
      Writer.line w "while (true)";
      write_block context w body;
      write_label context w label
  | Labeled (label, body) ->
      write_flat context w body;
      write_label context w label
  | Break label -> write_break w label
  | Fail { failure; at } ->
      Writer.line w "%a;" C_print.pp_expr (fail context failure ~at)
  | Switch { value; cases; default } -> write_switch tags w value cases default
  | Block body -> write_block context w body
  | Return (Constant (Zero Void)) -> Writer.line w "return;"
  | Return e -> Writer.line w "return %a;" (pp_operand tags) e

and write_else context w = function
  | [] -> ()
  | body ->
      Writer.line w "else";
      write_block context w body

(* Without braces, as clang takes no more than 2048 pairs inside one another and
   each case of a `switch` has the ones before it in its block. Every local has a
   name of its own, and C lets a `goto` skip a declaration. *)
and write_flat context w body = List.iter (write_stmt context w) body

and write_block context w body =
  Writer.line w "{";
  write_flat context (Writer.indented w) body;
  Writer.line w "}"

(* Declarations *)

let write_import tags w import =
  match import with
  | Import_function (global, ({ result; _ } as signature)) ->
      Writer.line w "extern %a %a%a%a;" (pp_result tags) result (pp_global tags)
        import (pp_params tags) signature pp_symbol global
  | Import_variable (global, slot) ->
      Writer.line w "extern %a %a%a;" (pp_slot tags) slot (pp_global tags)
        import pp_symbol global

let write_variable tags w ({ symbol; slot; value; span; file } : variable) =
  Writer.line
    (Writer.within w { file; span })
    "%a %a = %a;" (pp_slot tags) slot pp_native symbol (pp_initial tags) value

(* The names of the members are not kept: a member is known by its place. *)
let type_of : Aggregates.t -> ty = function
  | Adt { id; _ } | Declared { id; _ } -> Adt id
  | Incomplete ty -> ty
  | Array { element; length } -> Array { element; length }
  | Slice element -> Core_type.slice_of element

let write_type_declaration tags w aggregate =
  Writer.line w "%a;" (pp_ty tags) (type_of aggregate)

(* C cannot assign to a struct with a `const` member, and a local can get its
   first value after it is declared. *)
let pp_member_slot tags ppf ({ ty; access } : slot) =
  pp_slot tags ppf { ty; access = { access with constness = Mutable } }

let pp_numbered tags ppf index slot =
  Format.fprintf ppf " %a clam_%d;" (pp_member_slot tags) slot index

let pp_member_decl tags ppf index = function
  | Whole slot -> pp_numbered tags ppf index slot
  | Bits { slot; width } ->
      Format.fprintf ppf " %a clam_%d : %d;" (pp_member_slot tags) slot index
        width
  | Padding { ty; width } ->
      Format.fprintf ppf " %a : %d;" (pp_ty tags) ty width

let pp_members tags ppf : Aggregates.t -> unit = function
  | Declared _ | Incomplete _ -> ()
  | Adt { body = Struct members | Union members; _ } ->
      Iarray.iteri (pp_member_decl tags ppf) members
  | Adt { body = Enum_union { tag; payloads }; _ } ->
      Format.fprintf ppf " %a clam_tag;" Integer.pp tag;
      Format.fprintf ppf " union {%a };"
        (fun ppf -> Iarray.iteri (pp_numbered tags ppf))
        payloads
  | Array { element; length } ->
      Format.fprintf ppf " %a clam_0[%d];" (pp_ty tags) element length
  | Slice element ->
      Iarray.iteri (pp_member_decl tags ppf) (Core_type.slice_members element)

(* The attribute aligns each member to one byte. Only the pragma can give another
   limit where there are bit-fields. *)
let write_type_definition tags w (aggregate : Aggregates.t) =
  let pp_body ppf () =
    Format.fprintf ppf "%a {%a }" (pp_ty tags) (type_of aggregate)
      (pp_members tags) aggregate
  in
  match aggregate with
  | Declared _ | Incomplete _ -> ()
  | Adt { packing = Some 1; _ } ->
      Writer.line w "%a __attribute__((packed));" pp_body ()
  | Adt { packing = Some most; _ } ->
      Writer.line w "#pragma pack(push, %d)" most;
      Writer.line w "%a;" pp_body ();
      Writer.line w "#pragma pack(pop)"
  | Adt { packing = None; _ } | Array _ | Slice _ ->
      Writer.line w "%a;" pp_body ()

let write_function tags file_names w
    ({ symbol; params; result; body; span; closing_brace; file } : fn) =
  Writer.line w "";
  let context =
    {
      tags;
      file = File_names.find file file_names;
      jumped_to = Jumped_to.in_body body;
    }
  in
  let w = Writer.within w { file; span } in
  Writer.line w "%a %a(%a)" (pp_result tags) result pp_native symbol
    (C_print.pp_commas (pp_param tags))
    params;
  Writer.line w "{";
  write_flat context (Writer.indented w) body;
  Writer.line (Writer.within_part w closing_brace) "}"

(* Only the C made here is ours to fix, so a warning in a header is not shown. *)
let write_includes w text =
  match String.split_on_char '\n' (String.trim text) with
  | [ "" ] -> ()
  | lines -> Writer.header_lines w lines

let pp_path ppf path = C_print.pp_string ppf (Path.to_string path)

(* `clang-format` does not know the usual text for generated code. *)
let write_start w file file_names =
  Writer.line w "// Code generated by clam. DO NOT EDIT.";
  Writer.line w "// Source: %a" pp_path file;
  Writer.line w "// clang-format off";
  Writer.line w {|#include "clam.h"|};
  File_names.bindings file_names
  |> List.iter (fun (file, name) ->
      Writer.line w "static const char* %s = %a;" name pp_path file)

type parameters = No_parameters | Arguments
type entry_point = { main : Symbol.t; parameters : parameters }

(* C's `main`, which is at the program's own for a debugger. *)
let write_entry_point w functions { main; parameters } =
  Writer.line w "";
  let w =
    List.find_opt
      (fun ({ symbol; _ } : fn) -> Symbol.equal symbol main)
      functions
    |> Option.fold ~none:w ~some:(fun ({ span; file; _ } : fn) ->
        Writer.within w { file; span })
  in
  let write signature pp_args =
    Writer.line w "int main(%s)" signature;
    Writer.line w "{";
    Writer.line (Writer.indented w) "return %a(%t);" pp_native main pp_args;
    Writer.line w "}"
  in
  match parameters with
  | No_parameters -> write "void" ignore
  | Arguments ->
      let char = Core_type.unqualified (Integer (Plain_char Signed)) in
      let args =
        Core_type.pointer_to char |> Core_type.unqualified |> Core_type.slice_of
      in
      write "int argc, char** argv" (fun ppf ->
          Format.fprintf ppf "(%a){argv, (unsigned long)argc}"
            (pp_ty Tags.empty) args)

type emitted = { text : string; source_map : Source_map.t }

let emit ?source_lines ?entry_point ~root
    ({ file; imports; variables; functions; headers; adts = _ } as core) =
  let types = Aggregates.in_definition_order core in
  let tags = Tags.make types in
  let file_names = File_names.of_functions functions in
  let w = Writer.create source_lines in
  write_start w file file_names;
  C_include.include_all ~root (C_include.imports headers) |> write_includes w;
  Writer.line w "";
  List.iter (write_type_declaration tags w) types;
  List.iter (write_type_definition tags w) types;
  List.iter (write_import tags w) imports;
  List.iter (write_variable tags w) variables;
  List.iter (write_function tags file_names w) functions;
  Option.iter (write_entry_point w functions) entry_point;
  { text = Writer.text w; source_map = Writer.source_map w }

(* Stops the C compiler if its types are not those the program was checked
   with. *)
let pp_target ppf ({ char; int64; wchar; long_double } : Target.t) =
  let pp_same ppf (macro, ty) =
    Format.fprintf ppf
      "static_assert(_Generic((%s)0, %a: true, default: false));@\n" macro
      Integer.pp ty
  in
  Format.fprintf ppf
    {|static_assert(sizeof(int) == 4 && sizeof(long) == 8);
static_assert((char)-1 %s 0);
|}
    (match char with Signed -> "<" | Unsigned -> ">");
  Format.fprintf ppf "static_assert(__LDBL_MANT_DIG__ == %d);@\n"
    (Floating.precision (Long_double long_double));
  List.iter (pp_same ppf)
    [
      ("__SIZE_TYPE__", Integer.size);
      ("__INT64_TYPE__", Integer.Ranked (int64, Signed));
      ("__WCHAR_TYPE__", wchar);
    ]

let header = Prelude.header
let runtime target = Format.asprintf "%a%s" pp_target target Prelude.runtime

(* A warning is a bug in what is generated here, so those that a correct program
   can cause are off. *)
let warnings =
  [
    "-Werror";
    "-Wall";
    "-Wextra";
    "-Wconversion";
    "-Wsign-conversion";
    "-Wstrict-prototypes";
    "-Wshadow";
    "-Wundef";
    "-Wvla";
    (* Not every name that is made is used, and every operator is in
       parentheses. *)
    "-Wno-unused";
    "-Wno-unused-parameter";
    "-Wno-parentheses-equality";
    (* What a header says with `#warning`, as glibc does where `cc` defines
       `_FORTIFY_SOURCE`, as that of nix does, and does not optimize. *)
    "-Wno-cpp";
    (* What the program says, which can be pointless and is not wrong: the
       arguments of its `printf`, a result that C wants used, a comparison that
       is always false or is of two addresses, `x = x`, a `switch` on a
       `bool`, and a function that always calls itself. *)
    "-Wno-unused-result";
    "-Wno-format";
    "-Wno-format-security";
    "-Wno-literal-range";
    "-Wno-tautological-compare";
    "-Wno-type-limits";
    "-Wno-string-compare";
    "-Wno-address";
    "-Wno-self-assign";
    "-Wno-switch-bool";
    "-Wno-infinite-recursion";
  ]

let compiler_flags =
  C_include.dialect @ warnings @ [ "-fno-strict-aliasing"; "-ffp-contract=off" ]
