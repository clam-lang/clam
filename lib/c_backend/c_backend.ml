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

let pp_hash = C_name.pp_hash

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
let pp_application ppf ({ functor_; text_digest; _ } : Symbol.Application.t) =
  Format.fprintf ppf "%a%a_"
    (Format.pp_print_list ~pp_sep:(fun _ () -> ()) pp_inside)
    (Symbol.Application.path_in_body functor_)
    C_name.pp_digest text_digest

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
  | Of_clam A_struct -> "struct"
  | Of_clam A_union -> "union"
  | Of_clam An_enum_union -> "enum_union"
  (* Its name says it. *)
  | Of_header _ -> "header"

let local_name ({ index; kind; _ } : local) =
  let name =
    match kind with
    | Variable (Some name) -> name
    | Variable None | Temporary -> "tmp"
  in
  String.concat "_" [ "clam"; string_of_int index; name ]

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
  (match slot.alignment with
  | Own -> ()
  | Less bytes | More bytes -> Format.fprintf ppf "aligned%d_" bytes);
  Core_type.qualifiers slot |> Qualifier.qualifiers_text
  |> Format.pp_print_option pp_text ppf;
  pp_tag tags ppf (Core_type.drop_outer_restrict slot.ty)

let c_adt tags id : C_ast.ty =
  let { Tags.kind; _ } = Tags.find id tags in
  let name = Format.asprintf "clam_%a" (pp_adt_name tags) id in
  match kind with
  | Of_clam (A_struct | An_enum_union) -> Struct name
  | Of_clam A_union -> Union name
  | Of_header { written = Some written; _ } -> Header_type written
  | Of_header { written = None; _ } ->
      failwith "a value that has the type of an anonymous member"

let qualified access ty : C_ast.ty =
  Qualified ({ access; aliasing = May_alias }, ty)

(* Whether the type of what a pointer points to has the `restrict` that it has in
   the source.

   It has it in the type of a function, as a call through another type is
   undefined, and so has what a header declares: `int ( *f)(int* restrict* p)`.

   A variable of ours is without. A `restrict` is a promise about the block that
   the variable is in, and a block here can have more in it than in the source. *)
type inner_restrict = As_written | Left_out

(* If a parameter has a `restrict` behind a pointer, a variable has another type
   than it has in the type of the function ([inner_restrict]). *)
let rec is_restrict_behind_pointer : ty -> bool = function
  | Pointer { pointee; _ } as pointer ->
      let rec innermost_element : ty -> ty = function
        | Array { element; _ } -> innermost_element element
        | ( Integer _ | Floating _ | Bool | Void | Pointer _
          | Function_pointer _ | Adt _ | Abstract _ | Slice _ ) as ty ->
            ty
      in
      (Core_type.qualifiers (Core_type.pointee pointer)).aliasing = Restrict
      || is_restrict_behind_pointer (innermost_element pointee)
  | Array _ | Integer _ | Floating _ | Bool | Void | Function_pointer _ | Adt _
  | Abstract _ | Slice _ ->
      false

(* Which C a typedef with an alignment is for, as an array has two types there. *)
type aligned_form =
  | Behind_pointer of inner_restrict
  | In_variable  (** an array is in its struct *)

(* The name of the typedef for [slot], which has another alignment than its type
   has by itself. [write_aligned_type] defines it:

   {v
   typedef struct desc clam_aligned16_struct_desc __attribute__((aligned(16)));
   v} *)
let aligned_name tags form ({ ty; alignment; _ } : slot) =
  let bytes =
    match alignment with
    | Less bytes | More bytes -> bytes
    | Own -> failwith "a typedef for the alignment that a type has by itself"
  in
  let has_two_types =
    match form with
    | In_variable -> (
        match ty with
        | Array _ -> true
        | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
        | Adt _ | Abstract _ | Slice _ ->
            false)
    | Behind_pointer As_written -> is_restrict_behind_pointer ty
    | Behind_pointer Left_out -> false
  in
  let form =
    match form with
    | _ when not has_two_types -> ""
    | In_variable -> "value_"
    | Behind_pointer _ -> "written_"
  in
  Format.asprintf "clam_aligned%d_%s%a" bytes form (pp_tag tags)
    (Core_type.drop_outer_restrict ty)

(* The type of a value. An array is a struct, so that C can copy it. *)
let rec c_type inner tags : ty -> C_ast.ty = function
  | Integer ty -> Integer ty
  | Floating ty -> Floating ty
  | Bool -> Bool
  | Void -> Struct "clam_void"
  | Pointer { pointee = Void; access; _ } -> Pointer (qualified access Void)
  | Pointer { pointee; access; _ } as pointer ->
      let slot = Core_type.pointee pointer in
      let qualifiers : Qualifier.qualifiers =
        match inner with
        | As_written -> Core_type.qualifiers slot
        | Left_out -> { access; aliasing = May_alias }
      in
      let to_ : C_ast.ty =
        match slot.alignment with
        | Own -> c_place inner tags pointee
        | Less _ | More _ ->
            Typedef (aligned_name tags (Behind_pointer inner) slot)
      in
      Pointer (Qualified (qualifiers, to_))
  | Function_pointer signature -> Pointer (c_function tags signature)
  | Adt id -> c_adt tags id
  | Abstract symbol -> no_abstract_type symbol
  | (Array _ | Slice _) as ty ->
      Struct
        (Format.asprintf "clam_%a" (pp_tag tags)
           (Core_type.drop_outer_restrict ty))

(* The type of what a pointer points to, or an element. An array is one of C there,
   so an `int[3]* p` is an `int ( *p)[3]`, as in a header. *)
and c_place inner tags : ty -> C_ast.ty = function
  | Array { element; length } -> Array (c_place inner tags element, length)
  | ( Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
    | Adt _ | Abstract _ | Slice _ ) as ty ->
      c_type inner tags ty

(* Only what a function gives is C's `void`. Elsewhere it is an empty struct. *)
and c_result tags : ty -> C_ast.ty = function
  | Void -> Void
  | ( Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ | Adt _
    | Abstract _ | Array _ | Slice _ ) as ty ->
      c_type As_written tags ty

and c_function tags { params; result; is_variadic } : C_ast.ty =
  Function
    {
      result = c_result tags result;
      params = Iarray.to_list params |> List.map (c_type As_written tags);
      is_variadic;
    }

let c_ty = c_type Left_out

(* The type of a variable or a member of ours. *)
let c_slot tags ({ ty; access; alignment } as slot : slot) =
  match alignment with
  | Own -> qualified access (c_ty tags ty)
  | Less _ | More _ ->
      qualified access (Typedef (aligned_name tags In_variable slot))

let pp_ty tags ppf ty = C_print.pp_ty ppf (c_ty tags ty)

(* Short names for what is built most. *)

let address e : C_ast.expr = Unary (Address, e)
let deref e : C_ast.expr = Unary (Deref, e)
let cast ty e : C_ast.expr = Cast (ty, e)
let call name args : C_ast.expr = Call (Name name, args)

(* A pointer to a function of any type, which is never called as this one. A cast
   between two types of functions goes through it, as compilers warn of one that
   does not. *)
let any_function e = cast (Typedef "clam_function") e
let int value : C_ast.expr = Integer_literal (Integer.int, Z.of_int value)
let init_item init : C_ast.init_item = { designator = None; init }
let value e = init_item (C_ast.Value e)

let member e member : C_ast.expr =
  Member (e, Format.asprintf "%a" pp_member member)

let designated member init : C_ast.init_item =
  { designator = Some (Format.asprintf "%a" pp_member member); init }

(* Values *)

let global import : C_ast.expr =
  match Core_type.imported import with
  | Native symbol -> Name (Format.asprintf "%a" pp_native symbol)
  | C_symbol { name; never_returns = _ } ->
      Name (Format.asprintf "clam_extern_%s" name)
  | Header_function name | Header_macro name | Header_variable { name; _ } ->
      Header_name name

let pp_global ppf import = C_print.pp_expr ppf (global import)

let pp_noreturn ppf = function
  | C_symbol { never_returns = true; _ } ->
      Format.pp_print_string ppf "[[noreturn]] "
  | C_symbol { never_returns = false; _ }
  | Native _ | Header_function _ | Header_variable _ | Header_macro _ ->
      ()

let function_ f signature = global (Import_function (f, signature))
let variable v slot = global (Import_variable (v, slot))

let pp_symbol ppf = function
  | C_symbol { name; never_returns = _ } ->
      Format.fprintf ppf " CLAM_SYMBOL(\"%s\")" name
  | Native _ | Header_function _ | Header_variable _ | Header_macro _ -> ()

let failure_text = function
  | No_enumerator -> "no enumerator has the value of the operand of `#to_enum`"
  | No_case -> "the `switch` has no case for the value of its enum"
  | Returned -> "a `noreturn` function returned"

let text ({ element; units } : Long_texts.text) =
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
  C_ast.Text text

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
  (* Clang takes the `const` in `const int f(void)` for a part of the type. *)
  | Function { global = Header_function _ as f; signature } ->
      address (function_ f signature)
      |> cast (c_ty tags (Function_pointer signature))
  | Function { global = f; signature } -> address (function_ f signature)
  | Text { element; units } ->
      let long : Long_texts.text = { element; units } in
      Tags.long_text long tags
      |> Option.fold ~none:(text long) ~some:(fun name -> C_ast.Name name)
      |> cast (Pointer (qualified Qualifier.read_only (Integer element)))
  | Zero ty -> Compound (c_ty tags ty, [])
  | Align_of slot -> Alignof (c_slot tags slot)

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

let local at : C_ast.expr = Name (local_name at)

(* A `char` is no mistake here, but C compilers warn of one as a subscript, as it
   can be negative. Its value fits in an `int`. *)
let index : index -> C_ast.expr = function
  | Index_local ({ slot = { ty = Integer (Plain_char _); _ }; _ } as at) ->
      cast (Integer Integer.int) (local at)
  | Index_local at -> local at
  | Index_constant { ty; value } -> Integer_literal (ty, value)

(* C makes these itself, and only if no qualifier is lost. So there is no cast in
   the C from `int*` to `const int*` or to `void*`. If there was one everywhere,
   C could not say that a `const` is lost by mistake. Nor is there one from an
   `int(int*, int)*` to an `int(int* restrict, int)*`, which C has to find
   compatible, or a call through the second would be undefined. *)
let is_implicit ~from ~into =
  match (from, into) with
  | Function_pointer from, Function_pointer into ->
      Core_type.signatures_compatible from into
  (* Until C23, a pointer to an `int[2]` was not converted to one to a
     `const int[2]`, and compilers can still warn. *)
  | Pointer { pointee = Array _; access; _ }, Pointer into
    when into.pointee <> Void && access <> into.access ->
      false
  | Pointer from, Pointer into ->
      (into.pointee = Void
      || Core_type.equal
           (Core_type.drop_outer_restrict into.pointee)
           (Core_type.drop_outer_restrict from.pointee))
      && Qualifier.both_access from.access into.access = into.access
      && (into.pointee = Void
         || Qualifier.promises ~from:from.alignment ~into:into.alignment)
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
      | Adt _ | Abstract _ | Array _ | Slice _ ),
      _ ) ->
      false

let convert tags e ~from ~into =
  match (from, into) with
  | Function_pointer _, Function_pointer _ ->
      cast (c_ty tags into) (any_function e)
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
      | Adt _ | Abstract _ | Array _ | Slice _ ),
      _ ) ->
      cast (c_ty tags into) e

(* C can copy a struct and not an array, so an array of the program is a struct
   with an array in it. A pointer to one points to the array itself, as C's do:

   {v
   int[3] xs;             struct clam_array3_int clam_0_xs;
   int[3]* p = &xs;       int ( *clam_1_p)[3] = &clam_0_xs.clam_0;
   v}

   So what is read through a pointer is an array of C's, and so is an element of
   another array, as an `int[2][3]` has an `int clam_0[2][3]` in it. *)
type form =
  | As_value  (** C can assign it. An array is in its struct. *)
  | C_array

let form_behind_pointer : ty -> form = function
  | Array _ -> C_array
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Adt _ | Abstract _ | Slice _ ->
      As_value

(* The address of a part of what has a lower alignment than its type. For a
   `virtio::packed_desc* p`, whose `len` can be at any address, C has an
   `unsigned int*` for `&p->len`, and that is undefined if it is not at a multiple
   of 4. So the address is worked out in bytes:

   {v
   (clam_aligned1_uint* )((unsigned char* )p + __builtin_offsetof(struct desc, len))
   v} *)
type part_of_less_aligned = {
  address : C_ast.expr;  (** in bytes, as an `unsigned char*` *)
  container : C_ast.ty;
      (** what the next member is in, for its offset. An anonymous struct has no
          type in C, so this is the one around it. *)
}

(* A place so far, as the projections are followed one after another. For the text
   of Core `a.ptr[%2]`, where `a` is an `int[]`:

   {v
   root a              int[]    clam_0_a
   Member ptr          int*     clam_0_a.clam_0
   Deref_element %2    int      clam_0_a.clam_0[clam_2_tmp]
   v}

   The type is needed for the next step: a `void*` is cast before it is
   followed. *)
type typed_place = {
  slot : slot;
  e : C_ast.expr;
  form : form;
  inner : inner_restrict;  (** what the type of [e] has *)
  part : part_of_less_aligned option;
      (** if it is a part of a place whose alignment is [Less] *)
}

(* The array of C's in it, if it is an array. *)
let without_struct { slot = { ty; _ }; e; form; _ } : C_ast.expr =
  match (form, ty) with
  | As_value, Array _ -> Member (e, "clam_0")
  | C_array, _
  | ( As_value,
      ( Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
      | Adt _ | Abstract _ | Slice _ ) ) ->
      e

let add a b : C_ast.expr = Binary (a, Arith Add, b)

(* [part_of tags outer next] is the address of the part that [next] leads to, if
   [outer] is less aligned than its type is by itself. *)
let part_of tags ({ slot; part; _ } as outer) next ~into =
  let whole () =
    let bytes = Integer (Ranked (Char, Unsigned)) in
    let address =
      address (without_struct outer)
      |> cast (Pointer (qualified slot.access (c_ty tags bytes)))
    in
    { address; container = c_ty tags slot.ty }
  in
  let in_ { address; container = outer } =
    match next with
    | Member { member = { name = Some name; _ }; _ } ->
        {
          address = add address (Offsetof (outer, name));
          container = c_ty tags into.ty;
        }
    | Member { member = { name = None; _ }; _ } ->
        { address; container = outer }
    | Element at ->
        let count = cast (Integer Integer.size) (index at) in
        let size : C_ast.expr = Sizeof (c_place Left_out tags into.ty) in
        {
          address = add address (Binary (count, Arith Mul, size));
          container = c_ty tags into.ty;
        }
    | Deref | Deref_element _ | Tag _ ->
        failwith "a part of what is less aligned that is no member or element"
  in
  match (slot.alignment, next, part) with
  | _, (Deref | Deref_element _), _ | (Own | More _), _, None -> None
  | (Less _ | Own | More _), _, Some part -> Some (in_ part)
  | Less _, _, None -> Some (in_ (whole ()))

(* What is in a struct of a header is as the header has it. An anonymous member
   takes no step in C: `shape.side`. *)
let project_member tags ({ slot; e; _ } as from) next (m : member) =
  let slot' = Core_type.of_projection slot next in
  let part = part_of tags from next ~into:slot' in
  let of_ours =
    { slot = slot'; e = member e m; form = As_value; inner = Left_out; part }
  in
  match slot.ty with
  | Adt id -> (
      let { Tags.kind; _ } = Tags.find id tags in
      match (kind, m.name) with
      | Of_clam _, _ -> of_ours
      | Of_header _, Some name ->
          {
            slot = slot';
            e = Member (e, name);
            form = form_behind_pointer slot'.ty;
            inner = As_written;
            part;
          }
      | Of_header _, None -> { of_ours with e; inner = As_written })
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Abstract _ | Array _ | Slice _ ->
      of_ours

(* A pointer to something that is more aligned than its type points to the first of
   several only as one without that alignment: the next one can have less. *)
let first_element tags ty e =
  let pointee = Core_type.pointee ty in
  match pointee.alignment with
  | Own | Less _ -> e
  | More _ ->
      cast (c_ty tags (Core_type.pointer_to { pointee with alignment = Own })) e

let project tags ({ slot; e; _ } as from) next =
  let to_ e =
    let ({ ty; _ } as slot) = Core_type.of_projection slot next in
    let part = part_of tags from next ~into:slot in
    { from with slot; e; form = form_behind_pointer ty; part }
  in
  match next with
  | Deref -> to_ (deref (typed_pointer tags slot.ty e))
  | Member { member; _ } -> project_member tags from next member
  | Tag _ -> to_ (Member (e, "clam_tag"))
  | Element at -> to_ (Index (without_struct from, index at))
  | Deref_element at -> to_ (Index (first_element tags slot.ty e, index at))

(* A variable of C is as C has it. *)
let global_place global (slot : slot) =
  let form, inner =
    match global with
    | Native _ -> (As_value, Left_out)
    | C_symbol _ | Header_variable _ | Header_function _ | Header_macro _ ->
        (form_behind_pointer slot.ty, As_written)
  in
  { slot; e = variable global slot; form; inner; part = None }

let start = function
  | Local at as from ->
      {
        slot = Core_type.of_root from;
        e = local at;
        form = As_value;
        inner = Left_out;
        part = None;
      }
  | Global { global; slot } -> global_place global slot

let place tags { root; projections } =
  List.fold ~init:(start root) (project tags) projections

let as_written tags ty e =
  if is_restrict_behind_pointer ty then cast (c_type As_written tags ty) e
  else e

let as_ours tags ty e =
  if is_restrict_behind_pointer ty then cast (c_ty tags ty) e else e

(* Copies the bytes at [from] to [into], both of which are pointers. The two can
   be the same array, as in `*p = *q;`. *)
let copy tags ty ~from ~into =
  call "__builtin_memmove" [ into; from; Sizeof (c_place Left_out tags ty) ]

(* The elements of an array of C's, one by one. *)
let rec listed ty e : C_ast.init_item list =
  match ty with
  | Array { element; length } ->
      let item index =
        let e : C_ast.expr = Index (e, int index) in
        match form_behind_pointer element with
        | As_value -> value e
        | C_array -> init_item (Braces (listed element e))
      in
      List.init length item
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Adt _ | Abstract _ | Slice _ ->
      failwith "the elements of what is not an array"

(* What its bytes are copied from or to. *)
let address_of_bytes { e; part; _ } =
  Option.fold part ~none:(address e) ~some:(fun { address; _ } -> address)

(* What is at a place. An array of C's is copied to a new struct, which is then
   read:

   {v
   *(struct clam_array3_int* )memmove(&(struct clam_array3_int){}, p, 12)
   v}

   If C can't assign to its elements or copy their bytes, they are listed. *)
let as_value tags ({ slot = { ty; _ }; e; form; inner; _ } as at) : C_ast.expr =
  match (form, inner) with
  | As_value, As_written -> as_ours tags ty e
  | As_value, Left_out -> e
  | C_array, _
    when (not (Tags.is_assignable ty tags)) || Tags.has_volatile_member ty tags
    ->
      Compound (c_ty tags ty, [ init_item (Braces (listed ty e)) ])
  | C_array, _ ->
      let into = address (C_ast.Compound (c_ty tags ty, [])) in
      copy tags ty ~from:(address_of_bytes at) ~into
      |> cast (Pointer (c_ty tags ty))
      |> deref

(* The address of the place [at] as a pointer to a [pointee], which can say more of
   the alignment than [at] does. *)
let address_of tags (pointee : slot) ({ slot; inner; part; _ } as at) =
  let ty = Core_type.pointer_to pointee in
  match (part, pointee.alignment, inner) with
  | Some { address; _ }, _, _ -> cast (c_ty tags ty) address
  | None, (Less _ | More _), _ ->
      cast (c_ty tags ty) (address (without_struct at))
  | None, Own, As_written ->
      as_ours tags (Core_type.pointer_to slot) (address (without_struct at))
  | None, Own, Left_out -> address (without_struct at)

let operand tags : operand -> C_ast.expr = function
  | Constant value -> constant tags value
  | Load ({ projections; _ } as at) ->
      load (as_value tags (place tags at)) projections

(* How the parts of an aggregate become C. *)
type 'part parts = {
  value_of : 'part -> C_ast.expr;
  ty_of : 'part -> ty;
  elements : 'part -> C_ast.init_item list;
      (** what the braces of an array in another array have in them, which is an
          array of C's: `1` and `2` in
          [(struct clam_array2_array2_int){{{1, 2}, {3, 4}}}] *)
  named : 'part -> C_ast.init_item list;
      (** what is in an anonymous member of a header's struct, each with its
          name: `.side = 1` *)
}

let named_item name init : C_ast.init_item = { designator = Some name; init }

(* A part that is in the C as a header or an array has it. *)
let init_in_c tags { value_of; ty_of; elements; _ } part : C_ast.init =
  let ty = ty_of part in
  match form_behind_pointer ty with
  | As_value -> Value (as_written tags ty (value_of part))
  | C_array -> Braces (elements part)

let header_struct tags id =
  let { Tags.kind; _ } = Tags.find id tags in
  match kind with Of_header struct_ -> Some struct_ | Of_clam _ -> None

(* The value [e] of the type [from], for a member that is the [bit_field] if it is
   one. C has a bit-field of an enum be unsigned where the values of the enum are an
   `int`. *)
let stored_in_member tags ~bit_field ~from e =
  match bit_field with
  | Some ty when not (Core_type.equal ty from) -> cast (c_ty tags ty) e
  | Some _ | None -> e

let struct_items tags ({ value_of; ty_of; named; _ } as parts) ty values =
  let header =
    match ty with
    | Adt id -> header_struct tags id
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
    | Abstract _ | Array _ | Slice _ ->
        None
  in
  match (header, Tags.bit_fields_of_values ty tags) with
  | None, None -> List.map (fun part -> value (value_of part)) values
  | None, Some bit_fields ->
      List.map2
        (fun bit_field part ->
          value_of part
          |> stored_in_member tags ~bit_field ~from:(ty_of part)
          |> value)
        bit_fields values
  | Some { members; _ }, _ ->
      List.map2
        (fun name part ->
          match name with
          | Some _ -> init_item (init_in_c tags parts part)
          | None -> init_item (Braces (named part)))
        members values

let union_items tags ({ value_of; ty_of; named; _ } as parts) id (m : member)
    part =
  match (header_struct tags id, m.name) with
  | None, _ ->
      let value =
        stored_in_member tags
          ~bit_field:(Tags.bit_field (Adt id) ~index:m.index tags)
          ~from:(ty_of part) (value_of part)
      in
      [ designated m (Value value) ]
  | Some _, Some name -> [ named_item name (init_in_c tags parts part) ]
  | Some _, None -> named part

let aggregate tags ({ value_of; _ } as parts) : _ aggregate -> C_ast.expr =
  function
  | Make_struct (ty, values) ->
      Compound (c_ty tags ty, struct_items tags parts ty values)
  | Make_union { id; member; value } ->
      Compound (c_adt tags id, union_items tags parts id member value)
  | Make_case { id; case; tag; payload } ->
      Compound (c_adt tags id, case_items case tag (Value (value_of payload)))
  | Make_array { element; values } as array ->
      let values = Iarray.to_list values in
      let items =
        match form_behind_pointer element with
        | As_value -> List.map (fun part -> value (value_of part)) values
        | C_array ->
            List.map
              (fun part -> init_item (Braces (parts.elements part)))
              values
      in
      Compound
        (c_ty tags (Core_type.of_aggregate array), [ init_item (Braces items) ])

let elements_of_literal : C_ast.expr -> C_ast.init_item list = function
  | Compound (_, []) -> []
  | Compound (_, [ { init = Braces items; _ } ]) -> items
  | _ -> failwith "the elements of what is not a literal of an array"

let rec static tags : static -> C_ast.expr = function
  | Constant value -> constant tags value
  | Address_of { root; projections; slot } ->
      List.fold ~init:(static_root tags root) (project tags) projections
      |> address_of tags slot
  | Cast (into, value) when is_implicit ~from:(Core_type.of_static value) ~into
    ->
      static tags value
  | Cast (ty, value) ->
      convert tags (static tags value)
        ~from:(Core_type.of_static value)
        ~into:ty
  | Aggregate parts -> aggregate tags (static_parts tags) parts

and static_parts tags =
  {
    value_of = static tags;
    ty_of = Core_type.of_static;
    elements = (fun value -> elements_of_literal (static tags value));
    named = static_named tags;
  }

and static_named tags : static -> C_ast.init_item list = function
  | Constant (Zero _) -> []
  | Aggregate (Make_union { id; member; value }) ->
      union_items tags (static_parts tags) id member value
  | Aggregate (Make_struct (Adt id, values)) ->
      let members =
        header_struct tags id
        |> Option.fold ~none:[] ~some:(fun { C_include.members; _ } -> members)
      in
      List.map2
        (fun name value ->
          match name with
          | Some name ->
              [ named_item name (init_in_c tags (static_parts tags) value) ]
          | None -> static_named tags value)
        members values
      |> List.concat
  | Constant _ | Address_of _ | Cast _
  | Aggregate (Make_struct _ | Make_case _ | Make_array _) ->
      failwith "an anonymous member that is no struct and no union"

and static_root tags = function
  | Variable { global; slot } -> global_place global slot
  | Variable_at pointer ->
      let from =
        {
          slot = Core_type.unqualified (Core_type.of_static pointer);
          e = static tags pointer;
          form = As_value;
          inner = Left_out;
          part = None;
        }
      in
      project tags from Deref

(* C has no way to write an array that is in a variable into the braces of another
   one. It is left out there, and copied to its place afterwards: for an `int[2][2]`
   made of `a` and `b`,

   {v
   struct clam_array2_array2_int clam_2_both = {{{}, {}}};
   __builtin_memmove(&clam_2_both.clam_0[0], &clam_0_a, sizeof(struct clam_array2_int));
   __builtin_memmove(&clam_2_both.clam_0[1], &clam_1_b, sizeof(struct clam_array2_int));
   v}

   A struct with a `const` member can only be changed before it has a value. So the
   arrays in it are written one element after the other: [{clam_0_a.clam_0[0],
   clam_0_a.clam_0[1]}]. *)
let operand_elements tags ~whole = function
  | Constant value -> elements_of_literal (constant tags value)
  | Load ({ projections; _ } as at) as value ->
      let ty = Core_type.of_operand value in
      if Tags.is_assignable whole tags then []
      else load (without_struct (place tags at)) projections |> listed ty

(* [Lower] gives the other parts of an anonymous member their values one by
   one. *)
let operand_named = function
  | Constant (Zero _) -> []
  | Constant _ | Load _ -> failwith "a value of an anonymous member"

let operand_parts tags aggregate =
  let whole = Core_type.of_aggregate aggregate in
  {
    value_of = operand tags;
    ty_of = Core_type.of_operand;
    elements = operand_elements tags ~whole;
    named = operand_named;
  }

type copied_part = {
  part_ty : ty;
  from : place;
  into : C_ast.expr -> C_ast.expr;  (** the part, in that aggregate *)
}

type copied_parts = { whole : ty; parts : copied_part list }

let copied_part value ~into =
  let part_ty = Core_type.of_operand value in
  match (form_behind_pointer part_ty, value) with
  | C_array, Load from -> Some { part_ty; from; into }
  | (C_array | As_value), _ -> None

let copied_parts tags (aggregate : operand aggregate) =
  let copied_member (name, value) =
    Option.bind name (fun name ->
        copied_part value ~into:(fun e -> Member (e, name)))
  in
  let whole = Core_type.of_aggregate aggregate in
  let parts =
    match aggregate with
    | _ when not (Tags.is_assignable whole tags) -> []
    | Make_struct (Adt id, values) ->
        header_struct tags id
        |> Option.fold ~none:[] ~some:(fun { C_include.members; _ } ->
            List.combine members values |> List.filter_map copied_member)
    | Make_union { id; member = { name; _ }; value } ->
        header_struct tags id
        |> Option.fold ~none:[] ~some:(fun _ ->
            copied_member (name, value) |> Option.to_list)
    | Make_struct _ | Make_case _ -> []
    | Make_array { values; _ } ->
        Iarray.to_list values
        |> List.mapi (fun index value ->
            copied_part value ~into:(fun e ->
                Index (Member (e, "clam_0"), int index)))
        |> List.filter_map Fun.id
  in
  { whole; parts }

let has_copied_parts tags parts =
  match (copied_parts tags parts).parts with [] -> false | _ :: _ -> true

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
  | Address_of { place = at; slot } -> address_of tags slot (place tags at)
  | Aggregate parts -> aggregate tags (operand_parts tags parts) parts
  | Check_bound { kind; ty; value; limit; at } ->
      helper (bound_helper kind) (sign_suffix ty)
        ([ operand value; operand limit ] @ position context at)
  | Cast (into, e) when is_implicit ~from:(Core_type.of_operand e) ~into ->
      operand e
  | Cast (ty, e) ->
      convert tags (operand e) ~from:(Core_type.of_operand e) ~into:ty
  | Assert_present { ty = Function_pointer _ as ty; pointer; at } ->
      call "clam_present_function"
        (any_function (operand pointer) :: position context at)
      |> cast (c_ty tags ty)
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

let pp_declaration tags ppf (local : local) =
  C_print.pp_declaration ppf (c_slot tags local.slot, local_name local)

let given_name local = local_name local ^ "_given"

(* Whether the C of a parameter is another variable than the one of the program,
   which is then a copy of it. A `restrict` behind a pointer is only in the type of
   the function ([inner_restrict]), and a parameter of C has the alignment of its
   type. *)
let is_given ({ ty; alignment; _ } : slot) =
  match alignment with
  | More _ -> true
  | Own | Less _ -> is_restrict_behind_pointer ty

(* An array is a struct here, so one of `restrict` pointers is not `restrict`. *)
let pp_param tags ppf ({ slot = { ty; access; _ } as slot; _ } as local : local)
    =
  let aliasing : Qualifier.aliasing =
    match ty with
    | Pointer { aliasing; _ } -> aliasing
    | Integer _ | Floating _ | Bool | Void | Function_pointer _ | Adt _
    | Abstract _ | Array _ | Slice _ ->
        May_alias
  in
  let name = if is_given slot then given_name local else local_name local in
  C_print.pp_declaration ppf
    (Qualified ({ access; aliasing }, c_type As_written tags ty), name)

(* Those after the last parameter are variable arguments. *)
let rec with_types params args =
  match (params, args) with
  | param :: params, arg :: args -> (Some param, arg) :: with_types params args
  | [], args -> List.map (fun arg -> (None, arg)) args
  | _ :: _, [] -> failwith "a call with too few arguments"

let argument tags (param, e) =
  let e = operand tags e in
  Option.fold param ~none:e ~some:(fun ty -> as_written tags ty e)

(* A call. What is called decides how:

   {v
   a function from a header    (abs)(clam_1_n)
   a macro from a header       (NEXT)
   a function by its name      clam_m_6f8f5771_first(clam_0_p)
   a pointer                   clam_0_f(clam_1_n)
   v} *)
let called tags callee args : C_ast.expr =
  match callee with
  | Constant (Function { global = Header_macro _ as macro; signature }) ->
      function_ macro signature
  | Constant (Function { global = f; signature = { params; _ } as signature })
    ->
      Call
        ( function_ f signature,
          with_types (Iarray.to_list params) args |> List.map (argument tags) )
  | Constant _ | Load _ ->
      let ({ params; _ } : signature) =
        Core_type.signature (Core_type.of_operand callee)
      in
      Call
        ( operand tags callee,
          List.map (argument tags) (with_types (Iarray.to_list params) args) )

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

(* Takes away the macros that a struct of a header has a name in common with, until
   a [write_macro_lines] needs them. *)
let hide_macros tags w =
  Tags.hidden_macros tags
  |> List.iter (fun name ->
      Writer.line w "#pragma push_macro(\"%s\")" name;
      Writer.line w "#undef %s" name)

(* Lines with the text of a macro in them, which is not ours: `(id(3) + 1u)` has a
   conversion that we would not write. *)
let write_macro_lines tags w lines =
  Tags.hidden_macros tags
  |> List.iter (Writer.line w "#pragma pop_macro(\"%s\")");
  Writer.header_lines w lines;
  hide_macros tags w

let write_macro_line tags w format =
  Format.kasprintf (fun line -> write_macro_lines tags w [ line ]) format

let write_call tags w (result : local option) callee args =
  let value = called tags callee args in
  let write_line format =
    match callee with
    | Constant (Function { global = Header_macro _; _ }) ->
        write_macro_line tags w format
    | Constant _ | Load _ -> Writer.line w format
  in
  match (result, callee) with
  | None, _ -> write_line "%a;" C_print.pp_expr value
  | Some ({ slot = { ty; _ }; _ } as local), _ ->
      write_line "%a = %a;" (pp_declaration tags) local C_print.pp_expr
        (as_ours tags ty value)

(* One element after another, as the bytes of what is `volatile` can't be
   copied. *)
let rec write_elements w ty ~from ~into ~depth =
  match ty with
  | Array { element; length } ->
      let i = Format.asprintf "clam_i%d" depth in
      let at array : C_ast.expr = Index (array, Name i) in
      Writer.line w "for (unsigned long %s = 0; %s < %dUL; %s++)" i i length i;
      write_elements (Writer.indented w) element ~from:(at from) ~into:(at into)
        ~depth:(depth + 1)
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Adt _ | Abstract _ | Slice _ ->
      Writer.line w "%a = %a;" C_print.pp_expr into C_print.pp_expr from

(* Copies between two arrays, each of which is C's own or the struct that we have
   around one. *)
let write_copy tags w ty ~from ~into =
  if Tags.has_volatile_member ty tags then
    write_elements w ty ~from:(without_struct from) ~into:(without_struct into)
      ~depth:0
  else
    copy tags ty ~from:(address_of_bytes from) ~into:(address_of_bytes into)
    |> Writer.line w "%a;" C_print.pp_expr

(* The value [e] of the type [ty], which is a struct if it is an array. *)
let value_in_c ty e =
  {
    slot = Core_type.unqualified ty;
    e;
    form = As_value;
    inner = Left_out;
    part = None;
  }

let write_copied_parts tags w ({ whole; parts } : copied_parts) ~into:e =
  List.iter
    (fun { part_ty; from; into } ->
      let from = place tags from in
      let into =
        {
          slot = Core_type.unqualified part_ty;
          e = into e;
          form = C_array;
          inner = Left_out;
          part = None;
        }
      in
      if Tags.has_volatile_member whole tags then
        write_elements w part_ty ~from:(without_struct from) ~into:into.e
          ~depth:0
      else write_copy tags w part_ty ~from ~into)
    parts

(* [e] as what is assigned to [at]. *)
let stored_in tags ({ root; projections } : Core.place) ~from e =
  match List.rev projections with
  | Member { member = { index; _ }; _ } :: outer ->
      let outer = Core_type.of_place { root; projections = List.rev outer } in
      stored_in_member tags
        ~bit_field:(Tags.bit_field outer.ty ~index tags)
        ~from e
  | (Deref | Deref_element _ | Tag _ | Element _) :: _ | [] -> e

(* C can't assign an array of its own, so the bytes are copied. If a part of an
   aggregate is copied too, that is made in a variable first, as a part can be
   read from the place that is written. *)
let write_assignment ({ tags; _ } as context) w at e =
  let ({ form; slot = { ty; _ }; inner; _ } as into) = place tags at in
  let write w (from : typed_place) =
    match form with
    | As_value ->
        let value =
          match inner with
          | As_written -> as_written tags ty from.e
          | Left_out -> from.e
        in
        Writer.line w "%a = %a;" C_print.pp_expr into.e C_print.pp_expr value
    | C_array -> write_copy tags w ty ~from ~into
  in
  let write_from_variable write_parts =
    let name = "clam_value" in
    Writer.line w "{";
    let inner = Writer.indented w in
    Writer.line inner "%a = %a;" C_print.pp_declaration
      (c_ty tags ty, name)
      (pp_rvalue context) e;
    write_parts inner ~into:(C_ast.Name name);
    write inner (value_in_c ty (Name name));
    Writer.line w "}"
  in
  match e with
  | Use (Load from) when form = C_array || (place tags from).form = C_array ->
      write_copy tags w ty ~from:(place tags from) ~into
  | Aggregate parts when has_copied_parts tags parts ->
      write_from_variable (fun w ~into ->
          write_copied_parts tags w (copied_parts tags parts) ~into)
  | _ when form = C_array && Tags.has_volatile_member ty tags ->
      write_from_variable (fun _ ~into:_ -> ())
  | _ ->
      write w (value_in_c ty (rvalue context e |> stored_in tags at ~from:ty))

let write_volatile_read tags w local ({ projections; _ } as from) =
  let from = place tags from in
  match from.form with
  | As_value ->
      Writer.line w "%a = %a;" (pp_declaration tags) local C_print.pp_expr
        (load from.e projections)
  | C_array ->
      Writer.line w "%a;" (pp_declaration tags) local;
      write_elements w local.slot.ty ~from:from.e
        ~into:(Member (Name (local_name local), "clam_0"))
        ~depth:0

let write_volatile_write tags w at value =
  let into = place tags at in
  match into.form with
  | As_value ->
      let value = operand tags value |> stored_in tags at ~from:into.slot.ty in
      Writer.line w "%a = %a;" C_print.pp_expr into.e C_print.pp_expr value
  | C_array ->
      let from : C_ast.expr =
        match value with
        | Load from -> without_struct (place tags from)
        | Constant _ -> Member (operand tags value, "clam_0")
      in
      write_elements w into.slot.ty ~from ~into:into.e ~depth:0

let write_declaration ({ tags; _ } as context) w local e =
  let name : C_ast.expr = Name (local_name local) in
  match e with
  | Use (Load from)
    when (place tags from).form = C_array
         && Tags.is_assignable local.slot.ty tags ->
      Writer.line w "%a;" (pp_declaration tags) local;
      write_copy tags w local.slot.ty ~from:(place tags from)
        ~into:(value_in_c local.slot.ty name)
  | _ -> (
      Writer.line w "%a = %a;" (pp_declaration tags) local (pp_rvalue context) e;
      match e with
      | Aggregate parts when has_copied_parts tags parts ->
          write_copied_parts tags w (copied_parts tags parts) ~into:name
      | _ -> ())

let rec write_stmt ({ tags; _ } as context) w ({ kind; span } : stmt) =
  let w = Writer.within_part w span in
  match kind with
  | Declare (local, None) -> Writer.line w "%a;" (pp_declaration tags) local
  (* It can be a macro, whose address is always taken by itself. *)
  | Declare
      ( local,
        Some
          (Address_of
             {
               place = { root = Global { global = Header_variable _; _ }; _ };
               _;
             } as e) ) ->
      write_macro_line tags w "%a = %a;" (pp_declaration tags) local
        (pp_rvalue context) e
  | Declare (local, Some e) -> write_declaration context w local e
  | Assign (at, e) -> write_assignment context w at e
  | Read_volatile (local, from) -> write_volatile_read tags w local from
  | Write_volatile (at, e) -> write_volatile_write tags w at e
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
  | Return e ->
      operand tags e
      |> as_written tags (Core_type.of_operand e)
      |> Writer.line w "return %a;" C_print.pp_expr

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
  let write global ty =
    let name = Format.asprintf "%a" pp_global import in
    Writer.line w "%aextern %a%a;" pp_noreturn global C_print.pp_declaration
      (ty, name) pp_symbol global
  in
  match import with
  | Import_function (global, signature) ->
      write global (c_function tags signature)
  | Import_variable (global, ({ ty; access; _ } as slot)) ->
      let { form; inner; _ } = global_place global slot in
      let c_ty : C_ast.ty =
        match (slot.alignment, form) with
        | Own, As_value -> c_type inner tags ty
        | Own, C_array -> c_place inner tags ty
        | (Less _ | More _), As_value ->
            Typedef (aligned_name tags In_variable slot)
        | (Less _ | More _), C_array ->
            Typedef (aligned_name tags (Behind_pointer inner) slot)
      in
      write global (qualified access c_ty)

let write_long_text w (name, ({ element; units } : Long_texts.text)) =
  let unit_ ppf value =
    C_print.pp_expr ppf
      (Integer_literal (element, Integer.wrap element (Z.of_int value)))
  in
  Writer.line w "static const %a %s[] = {%a};" Integer.pp element name
    (C_print.pp_commas unit_)
    (Iarray.to_list units @ [ 0 ])

let write_variable tags w ({ symbol; slot; value; span; file } : variable) =
  let name = Format.asprintf "%a" pp_native symbol in
  Writer.line
    (Writer.within w { file; span })
    "%a = %a;" C_print.pp_declaration
    (c_slot tags slot, name)
    (pp_initial tags) value

(* The names of the members are not kept: a member is known by its place. *)
let type_of : Aggregates.t -> ty = function
  | Adt { id; _ } | Declared { id; _ } -> Adt id
  | Incomplete ty -> ty
  | Array { element; length } -> Array { element; length }
  | Slice element -> Core_type.slice_of element
  | Aligned { ty; _ } -> ty

(* The struct of a header with this aggregate's name, which C knows from there. *)
let header_struct_of tags aggregate =
  match type_of aggregate with
  | Core.Adt id -> header_struct tags id
  | _ -> None

(* A struct of a header with a tag can be declared again, which is all that C
   needs where its header is not included. *)
let write_type_declaration tags w (aggregate : Aggregates.t) =
  let ty = type_of aggregate in
  let write () = Writer.line w "%a;" (pp_ty tags) ty in
  match (header_struct_of tags aggregate, aggregate) with
  | _, Aligned _ -> ()
  | None, _ -> write ()
  | Some { written = Some written; _ }, (Declared _ | Incomplete _)
    when C_include.has_tag written ->
      write ()
  | Some _, _ -> ()

(* C cannot assign to a struct with a `const` member, and a local can get its
   first value after it is declared. *)
let pp_member_slot tags ppf (({ access; _ } as slot : slot), index) =
  C_print.pp_declaration ppf
    ( c_slot tags { slot with access = { access with constness = Mutable } },
      Format.asprintf "clam_%d" index )

let pp_numbered tags ppf index slot =
  Format.fprintf ppf " %a;" (pp_member_slot tags) (slot, index)

let pp_member_decl tags ppf index = function
  | Whole slot -> pp_numbered tags ppf index slot
  | Bits { slot; width } ->
      Format.fprintf ppf " %a : %d;" (pp_member_slot tags) (slot, index) width
  | Padding { ty; width } ->
      Format.fprintf ppf " %a : %d;" (pp_ty tags) ty width

let pp_members tags ppf : Aggregates.t -> unit = function
  | Declared _ | Incomplete _ | Aligned _ -> ()
  | Adt { body = Struct members | Union members; _ } ->
      Iarray.iteri (pp_member_decl tags ppf) members
  | Adt { body = Enum_union { tag; payloads }; _ } ->
      Format.fprintf ppf " %a clam_tag;" Integer.pp tag;
      Format.fprintf ppf " union {%a };"
        (fun ppf -> Iarray.iteri (pp_numbered tags ppf))
        payloads
  | Array { element; length } ->
      Format.fprintf ppf " %a;" C_print.pp_declaration
        (Array (c_place Left_out tags element, length), "clam_0")
  | Slice element ->
      Iarray.iteri (pp_member_decl tags ppf) (Core_type.slice_members element)

let has_no_member : Aggregates.t -> bool = function
  | Adt { body = Struct slots | Union slots; _ } -> Iarray.length slots = 0
  | Adt { body = Enum_union _; _ }
  | Declared _ | Incomplete _ | Array _ | Slice _ | Aligned _ ->
      false

(* The names of the typedefs for [slot], each with the type that it is for. Most
   types have one. *)
let aligned_types tags ({ ty; _ } as slot : slot) =
  let behind_pointer inner =
    (aligned_name tags (Behind_pointer inner) slot, c_place inner tags ty)
  in
  let in_variable = (aligned_name tags In_variable slot, c_ty tags ty) in
  [ behind_pointer Left_out ]
  @ (if is_restrict_behind_pointer ty then [ behind_pointer As_written ] else [])
  @ match ty with Array _ -> [ in_variable ] | _ -> []

let write_aligned_type tags w ({ alignment; _ } as slot : slot) =
  match alignment with
  | Own -> ()
  | Less bytes | More bytes ->
      aligned_types tags slot
      |> List.iter (fun (name, ty) ->
          Writer.line w "typedef %a __attribute__((aligned(%d)));"
            C_print.pp_declaration (ty, name) bytes)

let write_type_definition tags w (aggregate : Aggregates.t) =
  match (header_struct_of tags aggregate, aggregate) with
  | _, Aligned slot -> write_aligned_type tags w slot
  | Some _, _ | None, (Declared _ | Incomplete _) -> ()
  | None, (Adt _ | Array _ | Slice _) ->
      (* C has no struct without a member. *)
      let extension =
        if has_no_member aggregate then "__extension__ " else ""
      in
      Writer.line w "%s%a {%a };" extension (pp_ty tags) (type_of aggregate)
        (pp_members tags) aggregate

(* Assertions

   The compiler works with types and sizes that the C compiler decides, and `clang`
   can be another one than the clang that reads the headers. So the C asserts all
   that is taken for granted about it. What is the same in every module, as the
   size of a `long`, is in [pp_target]. *)

(* That [e], an expression, has the type [ty]. *)
let type_assertion e ty =
  Format.asprintf "CLAM_CHECK_TYPE(%s, %a);" e C_print.pp_ty ty

let layout_assertion pp_type ty (size : Core_layout.size) =
  let macro, ({ size; alignment } : Layout.t) =
    match size with
    | Exactly layout -> ("CLAM_CHECK_LAYOUT", layout)
    | At_most layout -> ("CLAM_CHECK_LAYOUT_AT_MOST", layout)
  in
  Format.asprintf "%s(%a, %a, %d);" macro pp_type ty Z.pp_print size alignment

let enum_assertion ({ written; integer } : C_include.enum) =
  type_assertion (Format.asprintf "(%s){0}" written) (Integer integer)

(* A whole array is copied between C's own and the struct that we have for one. *)
let array_assertion tags ~element ~length =
  let array = Array { element; length } in
  Format.asprintf "CLAM_CHECK_SAME_LAYOUT(%a, %a);" (pp_ty tags) array
    C_print.pp_ty
    (c_place Left_out tags array)

(* A bit-field has no address, and an anonymous member no name. *)
let member_assertions tags written (name, (member, offset)) =
  match (name, member) with
  | Some name, Whole slot ->
      [
        Format.asprintf "CLAM_CHECK_OFFSET(%s, %s, %d);" written name
          (offset / 8);
        type_assertion
          (Format.asprintf "&(*(%s*)0).%s" written name)
          (c_type As_written tags (Core_type.pointer_to slot));
      ]
  | None, Whole _ | (Some _ | None), (Bits _ | Padding _) -> []

let is_padding = function Padding _ -> true | Whole _ | Bits _ -> false

let struct_assertions tags sizes ({ id; body; layout; _ } : adt) =
  let size = Symbol.Body_id.Map.find id sizes in
  match (header_struct tags id, layout, body) with
  | None, _, _ -> [ layout_assertion (pp_ty tags) (Adt id) size ]
  | Some { written = None; _ }, _, _ -> []
  | ( Some { written = Some written; members },
      Some { offsets; _ },
      (Struct slots | Union slots) ) ->
      layout_assertion Format.pp_print_string written size
      :: (List.combine (Iarray.to_list slots) offsets
         |> List.filter (fun (member, _) -> not (is_padding member))
         |> List.combine members
         |> List.concat_map (member_assertions tags written))
  | Some { written = Some _; _ }, _, _ ->
      failwith "a struct of a header with no layout"

(* A compiler that does not know the attribute would leave it out. *)
let alignment_assertions tags ({ alignment; _ } as slot : slot) =
  match alignment with
  | Own -> []
  | Less bytes | More bytes ->
      aligned_types tags slot
      |> List.map (fun (name, _) ->
          Format.asprintf "static_assert(alignof(%s) == %d);" name bytes)

let type_assertions tags sizes : Aggregates.t -> string list = function
  | Declared _ | Incomplete _ -> []
  | Aligned slot -> alignment_assertions tags slot
  | Adt adt -> struct_assertions tags sizes adt
  | Array { element; length } -> [ array_assertion tags ~element ~length ]
  | Slice element ->
      [
        layout_assertion (pp_ty tags)
          (Core_type.slice_of element)
          (Exactly Layout.slice);
      ]

(* The type of a function, a variable or a macro of a header. *)
let use_assertion tags import =
  let name = Format.asprintf "%a" pp_global import in
  match import with
  | Import_function (Header_macro _, { result; _ }) ->
      type_assertion name (c_result tags result)
  | Import_function (_, { params; result; is_variadic }) ->
      Format.asprintf "CLAM_CHECK_FUNCTION(%s, %a, %a);" name C_print.pp_ty
        (c_result tags result) C_print.pp_params
        (Iarray.to_list params |> List.map (c_type As_written tags), is_variadic)
  | Import_variable (_, slot) ->
      c_type As_written tags (Core_type.pointer_to slot)
      |> type_assertion ("&" ^ name)

(* C can warn of any use of a name, as of a deprecated one. The use in the program
   gets the warning, so the assertion is a line of the header. *)
let write_assertions tags w core types enums =
  let sizes = Core_layout.sizes types in
  List.concat_map (type_assertions tags sizes) types
  @ List.map enum_assertion enums
  |> List.iter (Writer.line w "%s");
  let functions, others =
    Aggregates.used_of_headers core
    |> List.partition (fun import ->
        match Core_type.imported import with
        | Header_function _ -> true
        | Header_variable _ | Header_macro _ | Native _ | C_symbol _ -> false)
  in
  let write_lines write = function
    | [] -> ()
    | imports -> write (List.map (use_assertion tags) imports)
  in
  write_lines (Writer.header_lines w) functions;
  write_lines (write_macro_lines tags w) others

let write_given_param tags w ({ slot = { ty; _ } as slot; _ } as local : local)
    =
  if is_given slot then
    Writer.line w "%a = %a;" (pp_declaration tags) local C_print.pp_expr
      (as_ours tags ty (Name (given_name local)))

let write_function tags file_names w
    ({ symbol; params; result; body; span; closing_brace; file } : fn) =
  Writer.line w "";
  let is_assignable ty = Tags.is_assignable ty tags in
  let body = First_values.declare_with_value ~is_assignable body in
  let context =
    {
      tags;
      file = File_names.find file file_names;
      jumped_to = Jumped_to.in_body body;
    }
  in
  let w = Writer.within w { file; span } in
  let declarator =
    Format.asprintf "%a(%a)" pp_native symbol
      (C_print.pp_commas (pp_param tags))
      params
  in
  Writer.line w "%a" C_print.pp_declaration (c_result tags result, declarator);
  Writer.line w "{";
  List.iter (write_given_param tags (Writer.indented w)) params;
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

type header_names = {
  struct_of_header : Symbol.Body_id.t -> C_include.struct_ option;
  macros : String.Set.t;
}

let no_header_names =
  { struct_of_header = Fun.const None; macros = String.Set.empty }

let emit ?source_lines ?entry_point ~root
    ~header_names:{ struct_of_header; macros }
    ({ file; imports; variables; functions; headers; adts = _; declared = _ } as
     core) =
  let types = Aggregates.in_definition_order core in
  let enums =
    List.concat_map (fun { C_include.enums; _ } -> enums) headers
    |> List.sort_uniq Stdlib.compare
  in
  let long_texts = Long_texts.in_core core in
  let tags = Tags.make ~struct_of_header ~enums ~macros ~long_texts types in
  let file_names = File_names.of_functions functions in
  let w = Writer.create source_lines in
  write_start w file file_names;
  C_include.include_all ~root (C_include.imports headers) |> write_includes w;
  hide_macros tags w;
  Writer.line w "";
  List.iter (write_type_declaration tags w) types;
  List.iter (write_type_definition tags w) types;
  write_assertions tags w core types enums;
  List.iter (write_import tags w) (Declared_functions.once imports);
  List.iter (write_long_text w) (Long_texts.bindings long_texts);
  List.iter (write_variable tags w) variables;
  List.iter (write_function tags file_names w) functions;
  Option.iter (write_entry_point w functions) entry_point;
  { text = Writer.text w; source_map = Writer.source_map w }

(* What [Layout] takes for the size and the alignment of each type that has no
   others in it. *)
let scalars ~long_double : (C_ast.ty * Layout.t) list =
  let integer rank : C_ast.ty * Layout.t =
    let ty : Integer.t = Ranked (rank, Signed) in
    (Integer ty, Layout.of_integer ty)
  in
  let floating ty : C_ast.ty * Layout.t =
    (Floating ty, Layout.of_floating ty)
  in
  List.map integer [ Char; Short; Int; Long; Long_long ]
  @ [
      floating Float;
      floating Double;
      floating (Long_double long_double);
      (Bool, Layout.bool);
      (Struct "clam_void", Layout.nothing);
      (Pointer Void, Layout.pointer);
      (Typedef "clam_function", Layout.pointer);
    ]

(* The casts that we add ourselves go between types that are the same in memory:
   a pointer with `restrict` and one without ([as_ours]), and a string of C's and
   the integers of its characters ([text]). *)
let assertions_for_casts =
  {|CLAM_CHECK_SAME_LAYOUT(void* restrict, void*);
CLAM_CHECK_SAME_LAYOUT(typeof(*u""), unsigned short);
CLAM_CHECK_SAME_LAYOUT(typeof(*U""), unsigned int);
|}

(* Stops the C compiler if its types are not those the program was checked
   with. *)
let pp_target ppf ({ char; int64; wchar; long_double } : Target.t) =
  let pp_same ppf (macro, ty) =
    Format.fprintf ppf "CLAM_CHECK_TYPE((%s)0, %a);@\n" macro Integer.pp ty
  in
  let pp_scalar ppf (ty, layout) =
    layout_assertion C_print.pp_ty ty (Exactly layout)
    |> Format.fprintf ppf "%s@\n"
  in
  Format.fprintf ppf "#include \"clam.h\"@\n";
  List.iter (pp_scalar ppf) (scalars ~long_double);
  Format.pp_print_string ppf assertions_for_casts;
  Format.fprintf ppf "static_assert((char)-1 %s 0);@\n"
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
    (* Only C23, and what `clam.h` allows by name. *)
    "-pedantic-errors";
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
    (* What a header says with `#warning`, as glibc does where `clang` defines
       `_FORTIFY_SOURCE`, as that of nix does, and does not optimize. *)
    "-Wno-cpp";
    (* What the program says, which can be pointless and is not wrong: the
       arguments of its `printf`, a result that C wants used, a comparison that
       is always false or is of two addresses, `x = x`, a `switch` on a
       `bool`, a function that always calls itself, a null pointer for an
       argument that a header marks as `nonnull`, a name that a header marks as
       `deprecated`, a call that it warns of, and `2 ^ 31`, which looks like a
       power. *)
    "-Wno-unused-result";
    "-Wno-format";
    "-Wno-literal-range";
    "-Wno-tautological-compare";
    "-Wno-address";
    "-Wno-self-assign";
    "-Wno-switch-bool";
    "-Wno-infinite-recursion";
    "-Wno-deprecated-declarations";
    "-Wno-attribute-warning";
    "-Wno-xor-used-as-pow";
  ]

module Lines = Set.Make (Int)

let allow_noescape ~lines text =
  let lines = Lines.of_list lines in
  let write_line index line =
    if Lines.mem (index + 1) lines then
      Format.asprintf "CLAM_NOESCAPE_BEGIN %s CLAM_NOESCAPE_END" line
    else line
  in
  if Lines.is_empty lines then text
  else
    String.split_on_char '\n' text |> List.mapi write_line |> String.concat "\n"

let compiler_flags =
  C_include.dialect @ warnings @ [ "-fno-strict-aliasing"; "-ffp-contract=off" ]
