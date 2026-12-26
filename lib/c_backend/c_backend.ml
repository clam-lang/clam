open Core

(* Every name made here starts with `clam_`, so none is a C keyword or a C
   symbol the program uses. *)

(* The module's path tells apart two modules whose files have one name. *)
let pp_module ppf id =
  let hash = Symbol.Module_id.text id |> Digest.string |> Digest.to_hex in
  Format.fprintf ppf "%s_%s"
    (C_name.part (Symbol.Module_id.name id))
    (String.take 8 hash)

let pp_native ppf symbol =
  Format.fprintf ppf "clam_%a_%s" pp_module (Symbol.module_ symbol)
    (Symbol.name symbol)

let pp_struct_name tags ppf id =
  Format.fprintf ppf "%a_%s" pp_module
    (Symbol.Body_id.module_ id)
    (Tags.find id tags)

let pp_struct tags ppf id =
  Format.fprintf ppf "struct clam_%a" (pp_struct_name tags) id

let pp_local ppf ({ index; name; _ } : local) =
  Format.fprintf ppf "clam_%d_%s" index name

let pp_label ppf (Label index) = Format.fprintf ppf "clam_end_%d" index
let pp_member ppf ({ index; _ } : member) = Format.fprintf ppf "clam_%d" index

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
   Each kind of type starts in its own way, so no two types have one name. *)
let rec pp_tag tags ppf = function
  | Integer ty -> Format.pp_print_string ppf (helper_suffix ty)
  | Floating (Long_double _) -> Format.pp_print_string ppf "ldouble"
  | Floating ((Float | Double) as ty) -> Floating.pp ppf ty
  | Bool -> Format.pp_print_string ppf "bool"
  | Void_pointer -> Format.pp_print_string ppf "pointer"
  | Function_pointer -> Format.pp_print_string ppf "function"
  | Pointer ty -> Format.fprintf ppf "to_%a" (pp_tag tags) ty
  | Struct id -> Format.fprintf ppf "struct_%a" (pp_struct_name tags) id
  | Array { element; length } ->
      Format.fprintf ppf "array%d_%a" length (pp_tag tags) element
  | Slice element -> Format.fprintf ppf "slice_%a" (pp_tag tags) element

let rec pp_ty tags ppf = function
  | Integer ty -> Integer.pp ppf ty
  | Floating ty -> Floating.pp ppf ty
  | Bool -> Format.pp_print_string ppf "bool"
  | Pointer ty -> Format.fprintf ppf "%a*" (pp_ty tags) ty
  | Void_pointer -> Format.pp_print_string ppf "void*"
  | Function_pointer -> Format.pp_print_string ppf "clam_function"
  | Struct id -> pp_struct tags ppf id
  | (Array _ | Slice _) as ty ->
      Format.fprintf ppf "struct clam_%a" (pp_tag tags) ty

(* What a header declares can be a macro's name too, which the parentheses keep
   from being called. An array or a pointer has another type here than in the
   header, so a variable is seen as one of the type it has here. *)
let pp_global tags ppf = function
  | Native symbol -> pp_native ppf symbol
  | C_symbol name -> Format.fprintf ppf "clam_extern_%s" name
  | Header_function { name; _ } -> Format.fprintf ppf "(%s)" name
  | Header_variable { name; ty } ->
      Format.fprintf ppf "(*(%a*)&(%s))" (pp_ty tags) ty name

let pp_symbol ppf = function
  | C_symbol name -> Format.fprintf ppf " CLAM_SYMBOL(\"%s\")" name
  | Native _ | Header_function _ | Header_variable _ -> ()

let pp_result tags ppf = function
  | Some ty -> pp_ty tags ppf ty
  | None -> Format.pp_print_string ppf "void"

let pp_commas pp ppf list =
  let pp_sep ppf () = Format.pp_print_string ppf ", " in
  Format.pp_print_list ~pp_sep pp ppf list

let failure_text = function
  | No_enumerator -> "no enumerator has the value of the operand of `#to_enum`"
  | No_case -> "the `switch` has no case for the value of its enum"

(* A constant of a type narrower than `int` has no suffix, and C converts it. *)
let suffix : Integer.t -> string = function
  | Plain_char _ | Ranked ((Char | Short), _) | Ranked (Int, Signed) -> ""
  | Ranked (Int, Unsigned) -> "U"
  | Ranked (Long, Signed) -> "L"
  | Ranked (Long, Unsigned) -> "UL"
  | Ranked (Long_long, Signed) -> "LL"
  | Ranked (Long_long, Unsigned) -> "ULL"

(* C has no negative constants, so the smallest of a type is written as a sum. *)
let pp_integer ppf ty value =
  let suffix = suffix ty in
  if Z.sign value >= 0 then Format.fprintf ppf "%a%s" Z.pp_print value suffix
  else if Z.equal value (Integer.min ty) then
    Format.fprintf ppf "(%a%s - 1)" Z.pp_print (Z.succ value) suffix
  else Format.fprintf ppf "(%a%s)" Z.pp_print value suffix

(* In hexadecimal, which is exact. *)
let pp_floating (ty : Floating.t) ppf value =
  let suffix =
    match ty with Float -> "f" | Double -> "" | Long_double _ -> "l"
  in
  let is_less = Floating.compare Lt value Floating.zero in
  if Floating.is_finite value then
    Format.fprintf ppf "(%a%s)" Floating.pp_value value suffix
  else if is_less || Floating.compare Gt value Floating.zero then
    Format.fprintf ppf "(%s__builtin_inf%s())"
      (if is_less then "-" else "")
      suffix
  else Format.fprintf ppf "__builtin_nan%s(\"\")" suffix

let pp_string ppf text =
  let pp_char ppf = function
    | ('"' | '\\') as c -> Format.fprintf ppf "\\%c" c
    | ' ' .. '~' as c -> Format.pp_print_char ppf c
    | c -> Format.fprintf ppf "\\%03o" (Char.code c)
  in
  Format.fprintf ppf "\"%a\"" (fun ppf -> String.iter (pp_char ppf)) text

(* Hexadecimal escapes have no end of their own, so each unit is a literal,
   and C joins them. *)
let pp_wide_units prefix ppf units =
  Format.fprintf ppf "%s\"\"" prefix;
  List.iter (Format.fprintf ppf " %s\"\\x%x\"" prefix) units

let pp_text ppf element units =
  let pp_units ppf units =
    match Integer.width element with
    | 8 ->
        units |> List.map Char.chr |> List.to_seq |> String.of_seq
        |> pp_string ppf
    | 16 -> pp_wide_units "u" ppf units
    | 32 -> pp_wide_units "U" ppf units
    | _ -> failwith "a character of another width"
  in
  Format.fprintf ppf "((%a*)%a)" Integer.pp element pp_units units

(* The tag and the payload of an enum union, in braces. *)
let pp_case pp ppf (case : member) tag payload =
  let pp_payload ppf = Format.fprintf ppf ", .%a = %a" pp_member case pp in
  Format.fprintf ppf "{.clam_tag = %a%a}"
    (fun ppf -> pp_integer ppf tag)
    (Z.of_int case.index)
    (Format.pp_print_option pp_payload)
    payload

let rec pp_constant tags ppf = function
  | Bool_value b -> Format.pp_print_bool ppf b
  | Integer_value { ty; value } -> pp_integer ppf ty value
  | Floating_value { ty; value } -> pp_floating ty ppf value
  | Null _ -> Format.pp_print_string ppf "((void*)0)"
  | Function global ->
      Format.fprintf ppf "((clam_function)%a)" (pp_global tags) global
  | Address address -> pp_address tags ppf address
  | Text { element; units } -> pp_text ppf element units
  | Struct_value values ->
      Format.fprintf ppf "{%a}" (pp_commas (pp_constant tags)) values
  | Union_value { member; value } ->
      Format.fprintf ppf "{.%a = %a}" pp_member member (pp_constant tags) value
  | Case_value { case; tag; payload } ->
      pp_case (pp_constant tags) ppf case tag payload
  | Array_value values ->
      Format.fprintf ppf "{{%a}}" (pp_commas (pp_constant tags)) values
  | Zero_value -> Format.pp_print_string ppf "{}"
  | Slice_value { element; elements; length } ->
      Format.fprintf ppf "{%a, %dUL}" (pp_elements tags element) elements length

and pp_address tags ppf { global; path } =
  let pp_step ppf = function
    | To_member member -> Format.fprintf ppf ".%a" pp_member member
    | To_element index -> Format.fprintf ppf ".clam_0[%d]" index
  in
  Format.fprintf ppf "(&%a%a)" (pp_global tags) global
    (fun ppf -> List.iter (pp_step ppf))
    path

(* An array in braces after its type lasts as long as the program, outside a
   function. *)
and pp_elements tags element ppf = function
  | Unnamed [] -> pp_pointer_to_nothing tags ppf element
  | Unnamed values ->
      Format.fprintf ppf "(%a[]){%a}" (pp_ty tags) element
        (pp_commas (pp_constant tags))
        values
  | Starting_at address -> pp_address tags ppf address
  | Text_units units -> (
      match element with
      | Integer element -> pp_text ppf element units
      | _ -> failwith "text of what is not a character")

and pp_pointer_to_nothing tags ppf element =
  Format.fprintf ppf "((%a*)alignof(%a))" (pp_ty tags) element (pp_ty tags)
    element

type spelling = Infix of string | Helper of string

let spelling (op : Operator.arith) =
  match op with
  | Add -> Helper "clam_add"
  | Sub -> Helper "clam_sub"
  | Mul -> Helper "clam_mul"
  | Div -> Helper "clam_div"
  | Rem -> Helper "clam_rem"
  | Shl -> Helper "clam_shl"
  | Shr -> Helper "clam_shr"
  | Bit_and | Bit_xor | Bit_or -> Infix (Operator.arith_text op)

let position_helper = function
  | Index -> "clam_index"
  | Slice_end -> "clam_slice_end"
  | Slice_start -> "clam_slice_start"

let sign_suffix ty =
  match Integer.sign ty with Signed -> "signed" | Unsigned -> "unsigned"

(* As the last arguments of a helper that makes a check. *)
let pp_position ppf ({ line; column } : position) =
  Format.fprintf ppf "%d, %d" line column

(* C reads a bit-field as an `int` if that has its values, and as a type of its
   own if not. *)
let pp_read (member : member) ty pp ppf value =
  match ty with
  | Integer ty when member.is_bit_field ->
      Format.fprintf ppf "((%a)%a)" Integer.pp ty pp value
  | Integer _ | Floating _ | Bool | Pointer _ | Void_pointer | Function_pointer
  | Struct _ | Array _ | Slice _ ->
      pp ppf value

let rec pp_expr tags ppf = function
  | Constant constant -> pp_constant tags ppf constant
  | Load place -> pp_load (pp_place tags) ppf place
  | Address_of place -> Format.fprintf ppf "(&%a)" (pp_place tags) place
  | Member_of { value; member; ty } ->
      let pp ppf value =
        Format.fprintf ppf "%a.%a" (pp_expr tags) value pp_member member
      in
      pp_read member ty pp ppf value
  | Make_struct (id, values) ->
      Format.fprintf ppf "(%a){%a}" (pp_struct tags) id
        (pp_commas (pp_expr tags))
        values
  | Make_union { id; member; value } ->
      Format.fprintf ppf "(%a){.%a = %a}" (pp_struct tags) id pp_member member
        (pp_expr tags) value
  | Make_case { id; case; tag; payload } ->
      Format.fprintf ppf "(%a)" (pp_struct tags) id;
      pp_case (pp_expr tags) ppf case tag payload
  | Make_array { element; values } ->
      let ty = Array { element; length = List.length values } in
      Format.fprintf ppf "(%a){{%a}}" (pp_ty tags) ty
        (pp_commas (pp_expr tags))
        values
  | Zero ty -> Format.fprintf ppf "(%a){}" (pp_ty tags) ty
  | Make_slice { element; pointer; length } ->
      Format.fprintf ppf "(%a){%a, %a}" (pp_ty tags) (Slice element)
        (pp_expr tags) pointer (pp_expr tags) length
  | Pointer_to_nothing element -> pp_pointer_to_nothing tags ppf element
  | Slice_pointer slice -> Format.fprintf ppf "%a.clam_0" (pp_expr tags) slice
  | Slice_length slice -> Format.fprintf ppf "%a.clam_1" (pp_expr tags) slice
  | Check_position { kind; ty; value; limit; at } ->
      Format.fprintf ppf "%s_%s(%a, %a, %a)" (position_helper kind)
        (sign_suffix ty) (pp_expr tags) value (pp_expr tags) limit pp_position
        at
  | Cast (ty, e) ->
      Format.fprintf ppf "((%a)%a)" (pp_ty tags) ty (pp_expr tags) e
  | Assert_present { ty; pointer; at } ->
      Format.fprintf ppf "((%a)clam_present(%a, %a))" (pp_ty tags) ty
        (pp_expr tags) pointer pp_position at
  | Arith { op; ty; lhs; rhs; at } ->
      pp_arith tags ppf (spelling op) ty lhs rhs ~at
  | In_range { ty; value; range; at } -> pp_in_range tags ppf ty range value ~at
  | Floating_to_integer { from; into; value; at } ->
      pp_to_integer tags ppf from into value ~at
  (* C promotes the operand, which gives bits the type does not have. *)
  | Bit_not (ty, e) ->
      Format.fprintf ppf "((%a)~%a)" Integer.pp ty (pp_expr tags) e
  | Floating_arith { op; lhs; rhs; _ } ->
      Format.fprintf ppf "(%a %s %a)" (pp_expr tags) lhs
        (Floating.operator_text op)
        (pp_expr tags) rhs
  | Floating_negate e -> Format.fprintf ppf "(-%a)" (pp_expr tags) e
  | Compare (op, a, b) ->
      Format.fprintf ppf "(%a %s %a)" (pp_expr tags) a
        (Operator.compare_text op) (pp_expr tags) b
  | Is_nonzero e -> Format.fprintf ppf "(%a != 0)" (pp_expr tags) e
  | Not e -> Format.fprintf ppf "(!%a)" (pp_expr tags) e
  | Select { condition; then_; else_ } ->
      Format.fprintf ppf "(%a ? %a : %a)" (pp_expr tags) condition
        (pp_expr tags) then_ (pp_expr tags) else_

(* [pp_at] writes the place, as an ordinary lvalue or a `volatile` one. *)
and pp_load pp_at ppf place =
  match place with
  | Member { member; ty; _ } -> pp_read member ty pp_at ppf place
  | Local _ | Global _ | Deref _ | Tag _ | Payload _ | Element _
  | Pointed_element _ ->
      pp_at ppf place

and pp_place tags ppf : place -> unit = function
  | Local local -> pp_local ppf local
  | Global { global; _ } -> pp_global tags ppf global
  | Deref e -> Format.fprintf ppf "(*%a)" (pp_expr tags) e
  | Member { place; member; _ } | Payload { place; member; _ } ->
      Format.fprintf ppf "%a.%a" (pp_place tags) place pp_member member
  | Tag { place; _ } -> Format.fprintf ppf "%a.clam_tag" (pp_place tags) place
  | Element (place, index) ->
      Format.fprintf ppf "%a.clam_0[%a]" (pp_place tags) place (pp_expr tags)
        index
  | Pointed_element (pointer, index) ->
      Format.fprintf ppf "%a[%a]" (pp_expr tags) pointer (pp_expr tags) index

(* C23 makes an access through a `volatile` lvalue a volatile one, whatever the
   object was declared as. A bit-field has no address, so it is the outermost
   place that is seen as `volatile`. *)
and pp_volatile tags ppf : place -> unit = function
  | (Local _ | Global _) as place ->
      Format.fprintf ppf "(*(volatile typeof(%a)*)&%a)" (pp_place tags) place
        (pp_place tags) place
  | Deref e ->
      Format.fprintf ppf "(*(volatile typeof(*%a)*)%a)" (pp_expr tags) e
        (pp_expr tags) e
  | Pointed_element (pointer, index) ->
      Format.fprintf ppf "((volatile typeof(*%a)*)%a)[%a]" (pp_expr tags)
        pointer (pp_expr tags) pointer (pp_expr tags) index
  | Member { place; member; _ } | Payload { place; member; _ } ->
      Format.fprintf ppf "%a.%a" (pp_volatile tags) place pp_member member
  | Tag { place; _ } ->
      Format.fprintf ppf "%a.clam_tag" (pp_volatile tags) place
  | Element (place, index) ->
      Format.fprintf ppf "%a.clam_0[%a]" (pp_volatile tags) place (pp_expr tags)
        index

(* The checks are made in the widest type of the operand's sign. *)
and pp_in_range tags ppf ty { Integer.from = min; to_ = max } value ~at =
  let widest sign : Integer.t = Ranked (Long_long, sign) in
  let pp_max ppf () = pp_integer ppf (widest Unsigned) max in
  match Integer.sign ty with
  | Signed ->
      Format.fprintf ppf "((%a)clam_stored_signed(%a, %a, %a, %a))" Integer.pp
        ty (pp_expr tags) value
        (fun ppf -> pp_integer ppf (widest Signed))
        min pp_max () pp_position at
  | Unsigned ->
      Format.fprintf ppf "((%a)clam_stored_unsigned(%a, %a, %a))" Integer.pp ty
        (pp_expr tags) value pp_max () pp_position at

(* The checks of a `float` are made as a `double`, which has its values. *)
and pp_to_integer tags ppf from into value ~at =
  let from, long =
    match (from : Floating.t) with
    | Float | Double -> (Floating.Double, "")
    | Long_double _ -> (from, "_long")
  in
  let { Floating.above; below } = Floating.truncatable into ~from in
  Format.fprintf ppf "((%a)clam_to_integer%s_%s(%a, %a, %a, %a))" Integer.pp
    into long (sign_suffix into) (pp_expr tags) value (pp_floating from) above
    (pp_floating from) below pp_position at

and pp_arith tags ppf spelling ty a b ~at =
  match spelling with
  | Infix text ->
      Format.fprintf ppf "(%a %s %a)" (pp_expr tags) a text (pp_expr tags) b
  | Helper name ->
      Format.fprintf ppf "%s_%s(%a, %a, %a)" name (helper_suffix ty)
        (pp_expr tags) a (pp_expr tags) b pp_position at

let pp_params tags ppf { params; is_variadic; result = _ } =
  let rest = if is_variadic then ", ..." else "" in
  Format.fprintf ppf "(%a%s)" (pp_commas (pp_ty tags)) params rest

let pp_declaration tags ppf (local : local) =
  Format.fprintf ppf "%a %a" (pp_ty tags) local.ty pp_local local

(* Those after the last parameter are variable arguments. *)
let rec with_types params args =
  match (params, args) with
  | param :: params, arg :: args -> (Some param, arg) :: with_types params args
  | [], args -> List.map (fun arg -> (None, arg)) args
  | _ :: _, [] -> failwith "a call with too few arguments"

let rec pp_stmt tags ppf = function
  | Declare (local, None) ->
      Format.fprintf ppf "%a;" (pp_declaration tags) local
  | Declare (local, Some e) ->
      Format.fprintf ppf "%a = %a;" (pp_declaration tags) local (pp_expr tags) e
  | Assign (place, e) ->
      Format.fprintf ppf "%a = %a;" (pp_place tags) place (pp_expr tags) e
  | Read_volatile (local, place) ->
      Format.fprintf ppf "%a = %a;" (pp_declaration tags) local
        (pp_load (pp_volatile tags))
        place
  | Write_volatile (place, e) ->
      Format.fprintf ppf "%a = %a;" (pp_volatile tags) place (pp_expr tags) e
  | Call { result; callee; args } -> pp_call tags ppf result callee args
  | Discard e -> Format.fprintf ppf "(void)%a;" (pp_expr tags) e
  | If { condition; then_; else_ = [] } ->
      Format.fprintf ppf "if (%a) %a" (pp_expr tags) condition (pp_block tags)
        then_
  | If { condition; then_; else_ = [ (If _ as next) ] } ->
      Format.fprintf ppf "if (%a) %a else %a" (pp_expr tags) condition
        (pp_block tags) then_ (pp_stmt tags) next
  | If { condition; then_; else_ } ->
      Format.fprintf ppf "if (%a) %a else %a" (pp_expr tags) condition
        (pp_block tags) then_ (pp_block tags) else_
  | Loop { label; body } ->
      Format.fprintf ppf "while (true) %a@,%a:;" (pp_block tags) body pp_label
        label
  | Labeled (label, body) ->
      Format.fprintf ppf "%a%a:;" (pp_flat tags) body pp_label label
  | Break label -> pp_break ppf label
  | Fail { failure; at } ->
      Format.fprintf ppf "clam_fail(clam_file, %a, \"%s\");" pp_position at
        (failure_text failure)
  | Switch { value; cases; default } -> pp_switch tags ppf value cases default
  | Block body -> pp_block tags ppf body
  | Return None -> Format.pp_print_string ppf "return;"
  | Return (Some e) -> Format.fprintf ppf "return %a;" (pp_expr tags) e

and pp_break ppf label = Format.fprintf ppf "goto %a;" pp_label label

and pp_switch tags ppf value cases default =
  let pp_constants ppf =
    List.iter (Format.fprintf ppf "case %a: " (pp_constant tags))
  in
  let pp_case ppf (constants, label) =
    Format.fprintf ppf "@;<0 4>%a%a" pp_constants constants pp_break label
  in
  Format.fprintf ppf "switch (%a) {%a@;<0 4>default: %a@,}" (pp_expr tags) value
    (fun ppf -> List.iter (pp_case ppf))
    cases pp_break default

and pp_call tags ppf result callee args =
  let pp_result ppf =
    Option.iter (Format.fprintf ppf "%a = " (pp_declaration tags))
  in
  let pp_value ppf =
    match (callee, result) with
    | ( (Direct (Header_function _) | Header_expression _),
        Some ({ ty; _ } : local) ) ->
        pp_from_header tags ppf ty (fun ppf -> pp_called tags ppf callee args)
    | (Direct _ | Through _ | Header_expression _), _ ->
        pp_called tags ppf callee args
  in
  Format.fprintf ppf "%a%t;" pp_result result pp_value

and pp_called tags ppf callee args =
  match callee with
  | Direct (Header_function { params; _ } as global) ->
      Format.fprintf ppf "%a(%a)" (pp_global tags) global
        (pp_commas (pp_argument tags))
        (with_types params args)
  | Direct global ->
      Format.fprintf ppf "%a(%a)" (pp_global tags) global
        (pp_commas (pp_expr tags))
        args
  | Through { pointer; signature = { result; _ } as signature } ->
      Format.fprintf ppf "((%a (*)%a)%a)(%a)" (pp_result tags) result
        (pp_params tags) signature (pp_expr tags) pointer
        (pp_commas (pp_expr tags))
        args
  | Header_expression { text; gives = Value } -> Format.fprintf ppf "(%s)" text
  | Header_expression { text; gives = Pointer_to_place } ->
      Format.fprintf ppf "&(%s)" text

(* The structs of a header have a type of their own here, as an array in one is
   a value, with the same layout. So a pointer is converted, and a struct is
   read as one of the other type. *)
and pp_from_header tags ppf ty pp_value =
  match ty with
  | Integer _ | Floating _ | Bool -> pp_value ppf
  | Pointer _ | Void_pointer | Function_pointer ->
      Format.fprintf ppf "(%a)%t" (pp_ty tags) ty pp_value
  | Struct _ | Array _ | Slice _ ->
      Format.fprintf ppf "*(%a*)(typeof(%t)[1]){%t}" (pp_ty tags) ty pp_value
        pp_value

(* C converts `void*` to any pointer. *)
and pp_argument tags ppf (param, value) =
  match param with
  | None | Some ((Integer _ | Floating _ | Bool), _) -> pp_expr tags ppf value
  | Some ((Pointer _ | Void_pointer | Function_pointer), _) ->
      Format.fprintf ppf "(void*)%a" (pp_expr tags) value
  | Some (((Struct _ | Array _ | Slice _) as ty), written) ->
      Format.fprintf ppf "*(typeof(%s)*)(%a[1]){%a}" written (pp_ty tags) ty
        (pp_expr tags) value

(* Without braces, as clang takes no more than 2048 pairs inside one another and
   each case of a `switch` has the ones before it in its block. Every local has a
   name of its own, and C lets a `goto` skip a declaration. *)
and pp_flat tags ppf body =
  List.iter (Format.fprintf ppf "%a@," (pp_stmt tags)) body

and pp_block tags ppf body =
  Format.fprintf ppf "{%a@,}"
    (fun ppf ->
      List.iter (Format.fprintf ppf "@;<0 4>@[<v>%a@]" (pp_stmt tags)))
    body

let pp_import tags ppf = function
  | Import_function (global, ({ result; _ } as signature)) ->
      Format.fprintf ppf "extern %a %a%a%a;@," (pp_result tags) result
        (pp_global tags) global (pp_params tags) signature pp_symbol global
  | Import_address global ->
      Format.fprintf ppf "extern void %a()%a;@," (pp_global tags) global
        pp_symbol global
  | Import_variable (global, ty) ->
      Format.fprintf ppf "extern %a %a%a;@," (pp_ty tags) ty (pp_global tags)
        global pp_symbol global
  | Import_header _ -> ()

let pp_variable tags ppf ({ symbol; ty; value } : variable) =
  Format.fprintf ppf "%a %a = %a;@," (pp_ty tags) ty pp_native symbol
    (pp_constant tags) value

(* The names of the members are not kept: a member is known by its place. *)
let type_of : Aggregates.t -> ty = function
  | Struct { id; _ } | Opaque id -> Struct id
  | Array { element; length } -> Array { element; length }
  | Slice element -> Slice element

let pp_type_declaration tags ppf aggregate =
  Format.fprintf ppf "%a;@," (pp_ty tags) (type_of aggregate)

let pp_numbered tags ppf index ty =
  Format.fprintf ppf " %a clam_%d;" (pp_ty tags) ty index

let pp_field tags ppf index = function
  | Whole ty -> pp_numbered tags ppf index ty
  | Bits { ty; width } ->
      Format.fprintf ppf " %a clam_%d : %d;" (pp_ty tags) ty index width
  | Padding { ty; width } ->
      Format.fprintf ppf " %a : %d;" (pp_ty tags) ty width

let pp_members tags ppf : Aggregates.t -> unit = function
  | Opaque _ -> ()
  | Struct { body = Members members; _ } ->
      List.iteri (pp_field tags ppf) members
  (* Every type that has a body is a struct in C. *)
  | Struct { body = Alternatives members; _ } ->
      Format.fprintf ppf " union {%a };"
        (fun ppf -> List.iteri (pp_field tags ppf))
        members
  | Struct { body = Cases { tag; payloads }; _ } ->
      Format.fprintf ppf " %a clam_tag;" Integer.pp tag;
      (* C has no empty union. *)
      if List.exists Option.is_some payloads then
        Format.fprintf ppf " union {%a };"
          (fun ppf ->
            List.iteri (fun index -> Option.iter (pp_numbered tags ppf index)))
          payloads
  | Array { element; length } ->
      Format.fprintf ppf " %a clam_0[%d];" (pp_ty tags) element length
  | Slice element ->
      Format.fprintf ppf " %a* clam_0; %a clam_1;" (pp_ty tags) element
        Integer.pp
        (Ranked (Long, Unsigned))

let pp_type_definition tags ppf (aggregate : Aggregates.t) =
  let pp_plain ppf () =
    Format.fprintf ppf "%a {%a };@," (pp_ty tags) (type_of aggregate)
      (pp_members tags) aggregate
  in
  match aggregate with
  | Opaque _ -> ()
  | Struct { packing = Some most; _ } ->
      Format.fprintf ppf "#pragma pack(push, %d)@,%a#pragma pack(pop)@," most
        pp_plain ()
  | Struct { packing = None; _ } | Array _ | Slice _ -> pp_plain ppf ()

let pp_function tags ppf { symbol; params; result; body } =
  Format.fprintf ppf "@,%a %a(%a) %a@," (pp_result tags) result pp_native symbol
    (pp_commas (pp_declaration tags))
    params (pp_block tags) body

let pp_all pp ppf list = List.iter (pp ppf) list

(* The margin is out of reach, so that lines break only where asked. *)
let emit ~root
    ({ file; imports; variables; functions; headers; structs = _ } as core) =
  let types = Aggregates.used core in
  let tags = Tags.of_aggregates types in
  let buffer = Buffer.create 1024 in
  let ppf = Format.formatter_of_buffer buffer in
  Format.pp_set_geometry ppf ~max_indent:100_000 ~margin:100_001;
  Format.fprintf ppf
    "#include \"clam.h\"@.static const char* clam_file = \
     %a;@.%s@.@[<v>%a%a%a%a%a@]@."
    pp_string (Path.to_string file)
    (C_include.include_all ~root (C_include.imports headers))
    (pp_all (pp_type_declaration tags))
    types
    (pp_all (pp_type_definition tags))
    types
    (pp_all (pp_import tags))
    imports
    (pp_all (pp_variable tags))
    variables
    (pp_all (pp_function tags))
    functions;
  Buffer.contents buffer

(* Stops the C compiler if its types are not those the program was checked
   with. *)
let pp_target ppf ({ char; int64; wchar; long_double } : Target.t) =
  let pp_same ppf (macro, ty) =
    Format.fprintf ppf
      "static_assert(_Generic((%s)0, %a: true, default: false));@\n" macro
      Integer.pp ty
  in
  Format.fprintf ppf
    "static_assert(sizeof(int) == 4 && sizeof(long) == 8);@\n\
     static_assert((char)-1 %s 0);@\n"
    (match char with Signed -> "<" | Unsigned -> ">");
  Format.fprintf ppf "static_assert(__LDBL_MANT_DIG__ == %d);@\n"
    (Floating.precision (Long_double long_double));
  List.iter (pp_same ppf)
    [
      ("__SIZE_TYPE__", Integer.Ranked (Long, Unsigned));
      ("__INT64_TYPE__", Ranked (int64, Signed));
      ("__WCHAR_TYPE__", wchar);
    ]

let header = Prelude.header
let runtime target = Format.asprintf "%a%s" pp_target target Prelude.runtime

type parameters = No_parameters | Arguments

(* After the program's `main`, which has declared the types. *)
let entry_point ~main parameters =
  match parameters with
  | No_parameters ->
      Format.asprintf "\nint main(void) { return %a(); }\n" pp_native main
  | Arguments ->
      let args = Slice (Pointer (Integer (Plain_char Signed))) in
      Format.asprintf
        "\nint main(int argc, char** argv) { return %a((%a){argv, argc}); }\n"
        pp_native main (pp_ty Tags.empty) args

let compiler_flags =
  C_include.dialect @ [ "-w"; "-fno-strict-aliasing"; "-ffp-contract=off" ]
