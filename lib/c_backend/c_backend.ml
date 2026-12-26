open Core

(* Every name made here starts with `clam_`, so none is a C keyword or a C
   symbol the program uses. *)

(* The module's path tells apart two modules whose files have one name. *)
let pp_module ppf id =
  let hash = Symbol.Module_id.text id |> Digest.string |> Digest.to_hex in
  Format.fprintf ppf "%s_%s"
    (C_name.part (Symbol.Module_id.name id))
    (String.take 8 hash)

let pp_symbol_name ppf symbol =
  Format.fprintf ppf "%a_%s" pp_module (Symbol.module_ symbol)
    (Symbol.name symbol)

let pp_native ppf symbol = Format.fprintf ppf "clam_%a" pp_symbol_name symbol

let pp_adt_name tags ppf id =
  let { Tags.name; _ } = Tags.find id tags in
  Format.fprintf ppf "%a_%s" pp_module (Symbol.Body_id.module_ id) name

let kind_text tags id =
  let { Tags.kind; _ } = Tags.find id tags in
  match kind with
  | Struct -> "struct"
  | Union -> "union"
  | Enum_union -> "enum_union"

let pp_local ppf ({ index; name; _ } : local) =
  Format.fprintf ppf "clam_%d_%s" index (Option.value name ~default:"tmp")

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
  | Void -> Format.pp_print_string ppf "void"
  | Function_pointer { params; result; is_variadic } ->
      Format.fprintf ppf "function%d%s_%a" (List.length params)
        (if is_variadic then "v" else "")
        (pp_tag tags) result;
      List.iter (Format.fprintf ppf "_%a" (pp_tag tags)) params
  | Pointer ty -> Format.fprintf ppf "to_%a" (pp_tag tags) ty
  | Adt id ->
      Format.fprintf ppf "%s_%a" (kind_text tags id) (pp_adt_name tags) id
  | Abstract symbol -> Format.fprintf ppf "abstract_%a" pp_symbol_name symbol
  | Array { element; length } ->
      Format.fprintf ppf "array%d_%a" length (pp_tag tags) element
  | Slice element -> Format.fprintf ppf "slice_%a" (pp_tag tags) element

let c_adt tags id : C_ast.ty =
  let { Tags.kind; _ } = Tags.find id tags in
  let name = Format.asprintf "clam_%a" (pp_adt_name tags) id in
  match kind with Struct | Enum_union -> Struct name | Union -> Union name

(* What every pointer to a function is, in `clam.h`. *)
let c_function : C_ast.ty = Typedef "clam_function"

let rec c_ty tags : ty -> C_ast.ty = function
  | Integer ty -> Integer ty
  | Floating ty -> Floating ty
  | Bool -> Bool
  | Void -> Struct "clam_void"
  | Pointer ty -> Pointer (c_result tags ty)
  | Function_pointer _ -> c_function
  | Adt id -> c_adt tags id
  (* What it is in its own module is not known here. *)
  | Abstract symbol -> Struct (Format.asprintf "%a" pp_native symbol)
  | (Array _ | Slice _) as ty ->
      Struct (Format.asprintf "clam_%a" (pp_tag tags) ty)

(* What a function gives, or a pointer points to. *)
and c_result tags : ty -> C_ast.ty = function
  | Void -> Void
  | ( Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ | Adt _
    | Abstract _ | Array _ | Slice _ ) as ty ->
      c_ty tags ty

let pp_ty tags ppf ty = C_print.pp_ty ppf (c_ty tags ty)
let pp_result tags ppf result = C_print.pp_ty ppf (c_result tags result)

(* Short names for what is built most. *)

let address e : C_ast.expr = Unary (Address, e)
let deref e : C_ast.expr = Unary (Deref, e)
let cast ty e : C_ast.expr = Cast (ty, e)
let call name args : C_ast.expr = Call (Name name, args)
let int value : C_ast.expr = Integer_literal (Integer.int, Z.of_int value)
let size value : C_ast.expr = Integer_literal (Integer.size, Z.of_int value)
let field init : C_ast.field = { designator = None; init }
let value e = field (C_ast.Value e)

let member e member : C_ast.expr =
  Member (e, Format.asprintf "%a" pp_member member)

let designated member init : C_ast.field =
  { designator = Some (Format.asprintf "%a" pp_member member); init }

(* An array or a pointer has another type here than in the header, so a variable
   is seen as one of the type it has here. *)
let global tags : global -> C_ast.expr = function
  | Native symbol -> Name (Format.asprintf "%a" pp_native symbol)
  | C_symbol name -> Name (Format.asprintf "clam_extern_%s" name)
  | Header_function { name; _ } -> Header_name name
  | Header_variable { name; ty } ->
      Header_name name |> address |> cast (Pointer (c_ty tags ty)) |> deref

let pp_global tags ppf name = C_print.pp_expr ppf (global tags name)

let pp_symbol ppf = function
  | C_symbol name -> Format.fprintf ppf " CLAM_SYMBOL(\"%s\")" name
  | Native _ | Header_function _ | Header_variable _ -> ()

let failure_text = function
  | No_enumerator -> "no enumerator has the value of the operand of `#to_enum`"
  | No_case -> "the `switch` has no case for the value of its enum"

let text tags element units ~ty =
  let text : C_ast.text =
    match Integer.width element with
    | 8 -> Bytes (units |> List.map Char.chr |> List.to_seq |> String.of_seq)
    | 16 -> Units { prefix = "u"; units }
    | 32 -> Units { prefix = "U"; units }
    | _ -> failwith "a character of another width"
  in
  cast (c_ty tags ty) (Text text)

(* The tag and the payload of an enum union. *)
let case_fields (case : member) tag payload : C_ast.field list =
  let index : C_ast.expr = Integer_literal (tag, Z.of_int case.index) in
  { designator = Some "clam_tag"; init = Value index }
  :: [ designated case payload ]

let pointer_to_nothing tags element =
  cast (c_ty tags (Pointer element)) (Alignof (c_ty tags element))

let address_of tags { global = variable; path } =
  let address_of : C_ast.expr -> C_ast.expr = function
    | Unary (Deref, pointer) -> pointer
    | place -> address place
  in
  let step e : step -> C_ast.expr = function
    | To_member m -> member e m
    | To_element index -> Index (Member (e, "clam_0"), int index)
    | As ty -> deref (cast (c_ty tags (Pointer ty)) (address_of e))
  in
  List.fold ~init:(global tags variable) step path |> address_of

let rec constant tags : constant -> C_ast.init = function
  | Bool_value b -> Value (Bool_literal b)
  | Integer_value { ty; value } -> Value (Integer_literal (ty, value))
  | Floating_value { ty; value } -> Value (Floating_literal (ty, value))
  | Null _ -> Value (cast (Pointer Void) (int 0))
  | Function { global = f; _ } -> Value (cast c_function (global tags f))
  | Address address -> Value (address_of tags address)
  | Text { element; units; ty } -> Value (text tags element units ~ty)
  | Struct_value values -> Braces (constants tags values)
  | Union_value { member; value } ->
      Braces [ designated member (constant tags value) ]
  | Case_value { case; tag; payload } ->
      Braces (case_fields case tag (constant tags payload))
  | Array_value values -> Braces [ field (Braces (constants tags values)) ]
  | Zero_value -> Braces []
  | Slice_value { element; elements; length } ->
      Braces [ value (first_of tags element elements); value (size length) ]

and constants tags = List.map (fun value -> field (constant tags value))

(* An array in braces after its type lasts as long as the program, outside a
   function. *)
and first_of tags element : elements -> C_ast.expr = function
  | Unnamed [] -> pointer_to_nothing tags element
  | Unnamed values ->
      Compound (Array (c_ty tags element, None), constants tags values)
  | Starting_at address -> address_of tags address
  | Text_units units -> (
      match element with
      | Integer width -> text tags width units ~ty:(Pointer element)
      | _ -> failwith "text of what is not a character")

let pp_constant tags ppf value = C_print.pp_init ppf (constant tags value)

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

let position_helper = function
  | Index -> "clam_index"
  | Slice_end -> "clam_slice_end"
  | Slice_start -> "clam_slice_start"

let sign_suffix ty =
  match Integer.sign ty with Signed -> "signed" | Unsigned -> "unsigned"

let helper name suffix = call (Format.asprintf "%s_%s" name suffix)

(* The last arguments of a helper that makes a check. *)
let position ({ line; column } : position) = [ int line; int column ]

(* C reads a bit-field as an `int` if that has its values, and as a type of its
   own if not. *)
let read (member : member) ty e =
  match ty with
  | Integer ty when member.is_bit_field -> cast (Integer ty) e
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Adt _ | Abstract _ | Array _ | Slice _ ->
      e

let load at : place -> C_ast.expr = function
  | Member { member; ty; _ } as place -> read member ty (at place)
  | ( Local _ | Global _ | Deref _ | Tag _ | Payload _ | Element _
    | Pointed_element _ ) as place ->
      at place

(* The checks are made in the widest type of the operand's sign. *)
let in_range ty { Integer.from = min; to_ = max } value ~at =
  let widest sign value : C_ast.expr =
    Integer_literal (Ranked (Long_long, sign), value)
  in
  let limits =
    match Integer.sign ty with
    | Signed -> [ widest Signed min; widest Unsigned max ]
    | Unsigned -> [ widest Unsigned max ]
  in
  helper "clam_stored" (sign_suffix ty) ((value :: limits) @ position at)
  |> cast (Integer ty)

(* The checks of a `float` are made as a `double`, which has its values. *)
let to_integer ~from into value ~at =
  let from, name =
    match (from : Floating.t) with
    | Float | Double -> (Floating.Double, "clam_to_integer")
    | Long_double _ -> (from, "clam_to_integer_long")
  in
  let { Floating.above; below } = Floating.truncatable into ~from in
  let limit value : C_ast.expr = Floating_literal (from, value) in
  helper name (sign_suffix into)
    ([ value; limit above; limit below ] @ position at)
  |> cast (Integer into)

let rec expr tags : expr -> C_ast.expr = function
  | Constant value -> (
      match constant tags value with
      | Value e -> e
      | Braces _ -> failwith "a constant in braces outside of a variable")
  | Load at -> load (place tags) at
  | Address_of at -> address (place tags at)
  | Member_of { value; member = m; ty } ->
      read m ty (member (expr tags value) m)
  | Make_struct (id, values) -> Compound (c_adt tags id, values_of tags values)
  | Make_union { id; member; value } ->
      Compound (c_adt tags id, [ designated member (Value (expr tags value)) ])
  | Make_case { id; case; tag; payload } ->
      Compound (c_adt tags id, case_fields case tag (Value (expr tags payload)))
  | Make_array { element; values } ->
      let ty = Array { element; length = List.length values } in
      Compound (c_ty tags ty, [ field (Braces (values_of tags values)) ])
  | Zero ty -> Compound (c_ty tags ty, [])
  | Make_slice { element; pointer; length } ->
      Compound (c_ty tags (Slice element), values_of tags [ pointer; length ])
  | Pointer_to_nothing element -> pointer_to_nothing tags element
  | Slice_pointer slice -> Member (expr tags slice, "clam_0")
  | Slice_length slice -> Member (expr tags slice, "clam_1")
  | Check_position { kind; ty; value; limit; at } ->
      helper (position_helper kind) (sign_suffix ty)
        ([ expr tags value; expr tags limit ] @ position at)
  | Cast (ty, e) -> cast (c_ty tags ty) (expr tags e)
  | Assert_present { ty; pointer; at } ->
      call "clam_present" (expr tags pointer :: position at)
      |> cast (c_ty tags ty)
  | Arith { op; ty; lhs; rhs; at } -> (
      let lhs = expr tags lhs and rhs = expr tags rhs in
      match spelling op with
      | Infix -> Binary (lhs, Arith op, rhs)
      | Helper name ->
          helper name (helper_suffix ty) ([ lhs; rhs ] @ position at))
  | In_range { ty; value; range; at } -> in_range ty range (expr tags value) ~at
  | Floating_to_integer { from; into; value; at } ->
      to_integer ~from into (expr tags value) ~at
  (* C promotes the operand, which gives bits the type does not have. *)
  | Bit_not (ty, e) -> cast (Integer ty) (Unary (Bit_not, expr tags e))
  | Floating_arith { op; lhs; rhs; _ } ->
      Binary (expr tags lhs, Floating_arith op, expr tags rhs)
  | Floating_negate e -> Unary (Negate, expr tags e)
  | Compare (op, a, b) -> Binary (expr tags a, Compare op, expr tags b)
  | Not e -> Unary (Not, expr tags e)
  | Select { condition; then_; else_ } ->
      Conditional (expr tags condition, expr tags then_, expr tags else_)

and values_of tags = List.map (fun e -> value (expr tags e))

(* C has no value to read or write through a `void*`. *)
and typed_pointer tags e =
  match Core_type.pointee (Core_type.of_expr e) with
  | Void -> cast (Pointer (c_ty tags Void)) (expr tags e)
  | Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ | Adt _
  | Abstract _ | Array _ | Slice _ ->
      expr tags e

and place tags : place -> C_ast.expr = function
  | Local local -> Name (Format.asprintf "%a" pp_local local)
  | Global { global = variable; _ } -> global tags variable
  | Deref e -> deref (typed_pointer tags e)
  | Member { place = outer; member = m; _ }
  | Payload { place = outer; member = m; _ } ->
      member (place tags outer) m
  | Tag { place = outer; _ } -> Member (place tags outer, "clam_tag")
  | Element (array, index) ->
      Index (Member (place tags array, "clam_0"), expr tags index)
  | Pointed_element (pointer, index) ->
      Index (expr tags pointer, expr tags index)

(* C23 makes an access through a `volatile` lvalue a volatile one, whatever the
   object was declared as. A bit-field has no address, so it is the outermost
   place that is seen as `volatile`, by a macro in `clam.h`. *)
let rec volatile tags : place -> C_ast.expr = function
  | (Local _ | Global _ | Deref _ | Pointed_element _) as at ->
      call "CLAM_VOLATILE" [ place tags at ]
  | Member { place; member = m; _ } | Payload { place; member = m; _ } ->
      member (volatile tags place) m
  | Tag { place; _ } -> Member (volatile tags place, "clam_tag")
  | Element (array, index) ->
      Index (Member (volatile tags array, "clam_0"), expr tags index)

let pp_expr tags ppf e = C_print.pp_expr ppf (expr tags e)
let pp_place tags ppf at = C_print.pp_expr ppf (place tags at)
let pp_volatile tags ppf at = C_print.pp_expr ppf (volatile tags at)

let pp_params tags ppf { params; is_variadic; result = _ } =
  let rest = if is_variadic then ", ..." else "" in
  Format.fprintf ppf "(%a%s)" (C_print.pp_commas (pp_ty tags)) params rest

let pp_declaration tags ppf (local : local) =
  Format.fprintf ppf "%a %a" (pp_ty tags) local.ty pp_local local

(* Those after the last parameter are variable arguments. *)
let rec with_types params args =
  match (params, args) with
  | param :: params, arg :: args -> (Some param, arg) :: with_types params args
  | [], args -> List.map (fun arg -> (None, arg)) args
  | _ :: _, [] -> failwith "a call with too few arguments"

(* C converts `void*` to any pointer. *)
let argument tags (param, e) =
  let e = expr tags e in
  match param with
  | None | Some ((Void | Integer _ | Floating _ | Bool), _) -> e
  | Some ((Pointer _ | Function_pointer _), _) -> cast (Pointer Void) e
  | Some (((Adt _ | Abstract _ | Array _ | Slice _) as ty), written) ->
      Compound (Array (c_ty tags ty, Some 1), [ value e ])
      |> cast (Pointer (Typeof_header written))
      |> deref

let called tags callee args : C_ast.expr =
  match callee with
  | Direct (Header_function { params; _ } as f) ->
      Call (global tags f, List.map (argument tags) (with_types params args))
  | Direct f -> Call (global tags f, List.map (expr tags) args)
  | Through pointer ->
      let { params; result; is_variadic } =
        Core_type.signature (Core_type.of_expr pointer)
      in
      let ty : C_ast.ty =
        Pointer_to_function
          {
            result = c_result tags result;
            params = List.map (c_ty tags) params;
            is_variadic;
          }
      in
      Call (cast ty (expr tags pointer), List.map (expr tags) args)
  | Header_expression { text; gives = Value } -> Header_text text
  | Header_expression { text; gives = Pointer_to_place } ->
      address (Header_text text)

(* The structs of a header have a type of their own here, as an array in one is
   a value, with the same layout. So a pointer is converted, and a struct is
   read as one of the other type. *)
let from_header tags ty e =
  match ty with
  | Void | Integer _ | Floating _ | Bool -> e
  | Pointer _ | Function_pointer _ -> cast (c_ty tags ty) e
  | Adt _ | Abstract _ | Array _ | Slice _ ->
      Compound (Array (Typeof e, Some 1), [ value e ])
      |> cast (Pointer (c_ty tags ty))
      |> deref

let fail failure ~at =
  let text : C_ast.expr = Text (Bytes (failure_text failure)) in
  call "clam_fail" ((C_ast.Name "clam_file" :: position at) @ [ text ])

let rec pp_stmt tags ppf = function
  | Declare (local, None) ->
      Format.fprintf ppf "%a;" (pp_declaration tags) local
  | Declare (local, Some e) ->
      Format.fprintf ppf "%a = %a;" (pp_declaration tags) local (pp_expr tags) e
  | Assign (place, e) ->
      Format.fprintf ppf "%a = %a;" (pp_place tags) place (pp_expr tags) e
  | Read_volatile (local, place) ->
      Format.fprintf ppf "%a = %a;" (pp_declaration tags) local C_print.pp_expr
        (load (volatile tags) place)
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
      Format.fprintf ppf "%a;" C_print.pp_expr (fail failure ~at)
  | Switch { value; cases; default } -> pp_switch tags ppf value cases default
  | Block body -> pp_block tags ppf body
  | Return (Zero Void) -> Format.pp_print_string ppf "return;"
  | Return e -> Format.fprintf ppf "return %a;" (pp_expr tags) e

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
  let value = called tags callee args in
  let value =
    match (callee, result) with
    | ( (Direct (Header_function _) | Header_expression _),
        Some ({ ty; _ } : local) ) ->
        from_header tags ty value
    | (Direct _ | Through _ | Header_expression _), _ -> value
  in
  Format.fprintf ppf "%a%a;" pp_result result C_print.pp_expr value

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
  | Import_variable (global, ty) ->
      Format.fprintf ppf "extern %a %a%a;@," (pp_ty tags) ty (pp_global tags)
        global pp_symbol global
  | Import_header _ -> ()

let pp_variable tags ppf ({ symbol; ty; value } : variable) =
  Format.fprintf ppf "%a %a = %a;@," (pp_ty tags) ty pp_native symbol
    (pp_constant tags) value

(* The names of the members are not kept: a member is known by its place. *)
let type_of : Aggregates.t -> ty = function
  | Adt { id; _ } -> Adt id
  | Incomplete ty -> ty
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
  | Incomplete _ -> ()
  | Adt { body = Struct members | Union members; _ } ->
      List.iteri (pp_field tags ppf) members
  | Adt { body = Enum_union { tag; payloads }; _ } ->
      Format.fprintf ppf " %a clam_tag;" Integer.pp tag;
      Format.fprintf ppf " union {%a };"
        (fun ppf -> List.iteri (pp_numbered tags ppf))
        payloads
  | Array { element; length } ->
      Format.fprintf ppf " %a clam_0[%d];" (pp_ty tags) element length
  | Slice element ->
      Format.fprintf ppf " %a clam_0; %a clam_1;" (pp_ty tags) (Pointer element)
        Integer.pp Integer.size

let pp_type_definition tags ppf (aggregate : Aggregates.t) =
  let pp_plain ppf () =
    Format.fprintf ppf "%a {%a };@," (pp_ty tags) (type_of aggregate)
      (pp_members tags) aggregate
  in
  match aggregate with
  | Incomplete _ -> ()
  | Adt { packing = Some most; _ } ->
      Format.fprintf ppf "#pragma pack(push, %d)@,%a#pragma pack(pop)@," most
        pp_plain ()
  | Adt { packing = None; _ } | Array _ | Slice _ -> pp_plain ppf ()

let pp_function tags ppf { symbol; params; result; body } =
  Format.fprintf ppf "@,%a %a(%a) %a@," (pp_result tags) result pp_native symbol
    (C_print.pp_commas (pp_declaration tags))
    params (pp_block tags) body

let pp_all pp ppf list = List.iter (pp ppf) list

(* The margin is out of reach, so that lines break only where asked. *)
let emit ~root
    ({ file; imports; variables; functions; headers; adts = _ } as core) =
  let types = Aggregates.used core in
  let tags = Tags.of_aggregates types in
  let buffer = Buffer.create 1024 in
  let ppf = Format.formatter_of_buffer buffer in
  Format.pp_set_geometry ppf ~max_indent:100_000 ~margin:100_001;
  Format.fprintf ppf
    {|#include "clam.h"
static const char* clam_file = %a;
%s@.@[<v>%a%a%a%a%a@]@.|}
    C_print.pp_string (Path.to_string file)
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

type parameters = No_parameters | Arguments

(* After the program's `main`, which has declared the types. *)
let entry_point ~main parameters =
  match parameters with
  | No_parameters ->
      Format.asprintf {|
int main(void) { return %a(); }
|} pp_native main
  | Arguments ->
      let args = Slice (Pointer (Integer (Plain_char Signed))) in
      Format.asprintf
        {|
int main(int argc, char** argv) { return %a((%a){argv, argc}); }
|}
        pp_native main (pp_ty Tags.empty) args

let compiler_flags =
  C_include.dialect @ [ "-w"; "-fno-strict-aliasing"; "-ffp-contract=off" ]
