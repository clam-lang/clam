open Core

(* Every name made here starts with `c6_`, so none is a C keyword or a C
   symbol the program uses. *)

(* The module's path tells apart two modules whose files have one name. *)
let pp_module ppf id =
  let hash = Symbol.Module_id.path id |> Digest.string |> Digest.to_hex in
  Format.fprintf ppf "%s_%s"
    (String.map
       (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9') as c -> c | _ -> '_')
       (Symbol.Module_id.name id))
    (String.take 8 hash)

let pp_native ppf symbol =
  Format.fprintf ppf "c6_%a_%s" pp_module (Symbol.module_ symbol)
    (Symbol.name symbol)

(* A struct's name says where its body is, which every module that uses it
   agrees on. *)
let pp_struct ppf id =
  let open Symbol.Struct_id in
  Format.fprintf ppf "struct c6_%a_%s%d" pp_module (module_ id)
    (match origin id with Interface -> "i" | Implementation -> "m")
    (start id)

let pp_global ppf = function
  | Native symbol -> pp_native ppf symbol
  | C_symbol name -> Format.pp_print_string ppf name

let pp_local ppf ({ index; name; _ } : local) =
  Format.fprintf ppf "c6_%d_%s" index name

let pp_label ppf (Label index) = Format.fprintf ppf "c6_end_%d" index
let pp_member ppf ({ index; _ } : member) = Format.fprintf ppf "c6_%d" index

let rec pp_ty ppf = function
  | Integer ty -> Integer.pp ppf ty
  | Bool -> Format.pp_print_string ppf "bool"
  | Pointer ty -> Format.fprintf ppf "%a*" pp_ty ty
  | Void_pointer -> Format.pp_print_string ppf "void*"
  | Struct id -> pp_struct ppf id

let pp_result ppf = function
  | Some ty -> pp_ty ppf ty
  | None -> Format.pp_print_string ppf "void"

let pp_commas pp ppf list =
  let pp_sep ppf () = Format.pp_print_string ppf ", " in
  Format.pp_print_list ~pp_sep pp ppf list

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

let rec pp_constant ppf = function
  | Bool_value b -> Format.pp_print_bool ppf b
  | Integer_value { ty; value } -> pp_integer ppf ty value
  | Null -> Format.pp_print_string ppf "((void*)0)"
  | Address { global; members } ->
      let pp_members ppf = List.iter (Format.fprintf ppf ".%a" pp_member) in
      Format.fprintf ppf "(&%a%a)" pp_global global pp_members members
  | Struct_value values ->
      Format.fprintf ppf "{%a}" (pp_commas pp_constant) values

type spelling = Infix of string | Helper of string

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

let spelling (op : Operator.arith) =
  match op with
  | Add -> Helper "c6_add"
  | Sub -> Helper "c6_sub"
  | Mul -> Helper "c6_mul"
  | Div -> Helper "c6_div"
  | Rem -> Helper "c6_rem"
  | Shl -> Helper "c6_shl"
  | Shr -> Helper "c6_shr"
  | Bit_and | Bit_xor | Bit_or -> Infix (Operator.arith_text op)

(* As the last arguments of a helper that makes a check. *)
let pp_position ppf ({ line; column } : position) =
  Format.fprintf ppf "%d, %d" line column

let rec pp_expr ppf = function
  | Constant constant -> pp_constant ppf constant
  | Load place -> pp_place ppf place
  | Address_of place -> Format.fprintf ppf "(&%a)" pp_place place
  | Member_of (e, member) ->
      Format.fprintf ppf "%a.%a" pp_expr e pp_member member
  | Make_struct (id, values) ->
      Format.fprintf ppf "(%a){%a}" pp_struct id (pp_commas pp_expr) values
  | Cast (ty, e) -> Format.fprintf ppf "((%a)%a)" pp_ty ty pp_expr e
  | Assert_present { ty; pointer; at } ->
      Format.fprintf ppf "((%a)c6_present(%a, %a))" pp_ty ty pp_expr pointer
        pp_position at
  | Arith { op; ty; lhs; rhs; at } -> pp_arith ppf (spelling op) ty lhs rhs ~at
  | Narrow { from; into; value; at } -> pp_narrow ppf from into value ~at
  (* C promotes the operand, which gives bits the type does not have. *)
  | Bit_not (ty, e) -> Format.fprintf ppf "((%a)~%a)" Integer.pp ty pp_expr e
  | Compare (op, a, b) ->
      Format.fprintf ppf "(%a %s %a)" pp_expr a (Operator.compare_text op)
        pp_expr b
  | Is_nonzero e -> Format.fprintf ppf "(%a != 0)" pp_expr e
  | Not e -> Format.fprintf ppf "(!%a)" pp_expr e
  | Select { condition; then_; else_ } ->
      Format.fprintf ppf "(%a ? %a : %a)" pp_expr condition pp_expr then_
        pp_expr else_

and pp_place ppf : place -> unit = function
  | Local local -> pp_local ppf local
  | Global global -> pp_global ppf global
  | Deref e -> Format.fprintf ppf "(*%a)" pp_expr e
  | Member (place, member) ->
      Format.fprintf ppf "%a.%a" pp_place place pp_member member

(* The checks are made in the widest type of the operand's sign. *)
and pp_narrow ppf from into value ~at =
  let widest sign : Integer.t = Ranked (Long_long, sign) in
  let pp_max ppf () = pp_integer ppf (widest Unsigned) (Integer.max into) in
  match Integer.sign from with
  | Signed ->
      Format.fprintf ppf "((%a)c6_narrow_signed(%a, %a, %a, %a))" Integer.pp
        into pp_expr value
        (fun ppf -> pp_integer ppf (widest Signed))
        (Integer.min into) pp_max () pp_position at
  | Unsigned ->
      Format.fprintf ppf "((%a)c6_narrow_unsigned(%a, %a, %a))" Integer.pp into
        pp_expr value pp_max () pp_position at

and pp_arith ppf spelling ty a b ~at =
  match spelling with
  | Infix text -> Format.fprintf ppf "(%a %s %a)" pp_expr a text pp_expr b
  | Helper name ->
      Format.fprintf ppf "%s_%s(%a, %a, %a)" name (helper_suffix ty) pp_expr a
        pp_expr b pp_position at

let pp_declaration ppf (local : local) =
  Format.fprintf ppf "%a %a" pp_ty local.ty pp_local local

let rec pp_stmt ppf = function
  | Declare (local, None) -> Format.fprintf ppf "%a;" pp_declaration local
  | Declare (local, Some e) ->
      Format.fprintf ppf "%a = %a;" pp_declaration local pp_expr e
  | Assign (place, e) -> Format.fprintf ppf "%a = %a;" pp_place place pp_expr e
  | Call { result; callee; args } -> pp_call ppf result callee args
  | Discard e -> Format.fprintf ppf "(void)%a;" pp_expr e
  | If { condition; then_; else_ = [] } ->
      Format.fprintf ppf "if (%a) %a" pp_expr condition pp_block then_
  | If { condition; then_; else_ } ->
      Format.fprintf ppf "if (%a) %a else %a" pp_expr condition pp_block then_
        pp_block else_
  | Loop { label; body } ->
      Format.fprintf ppf "while (true) %a@,%a:;" pp_block body pp_label label
  | Labeled (label, body) ->
      Format.fprintf ppf "%a@,%a:;" pp_block body pp_label label
  | Break label -> pp_break ppf label
  | Switch { value; cases; default } -> pp_switch ppf value cases default
  | Block body -> pp_block ppf body
  | Return None -> Format.pp_print_string ppf "return;"
  | Return (Some e) -> Format.fprintf ppf "return %a;" pp_expr e

and pp_break ppf label = Format.fprintf ppf "goto %a;" pp_label label

and pp_switch ppf value cases default =
  let pp_constants ppf =
    List.iter (Format.fprintf ppf "case %a: " pp_constant)
  in
  let pp_case ppf (constants, label) =
    Format.fprintf ppf "@;<0 4>%a%a" pp_constants constants pp_break label
  in
  Format.fprintf ppf "switch (%a) {%a@;<0 4>default: %a@,}" pp_expr value
    (fun ppf -> List.iter (pp_case ppf))
    cases pp_break default

and pp_call ppf result callee args =
  let pp_result ppf = Option.iter (Format.fprintf ppf "%a = " pp_declaration) in
  Format.fprintf ppf "%a%a(%a);" pp_result result pp_global callee
    (pp_commas pp_expr) args

and pp_block ppf body =
  Format.fprintf ppf "{%a@,}"
    (fun ppf -> List.iter (Format.fprintf ppf "@;<0 4>@[<v>%a@]" pp_stmt))
    body

let pp_import ppf = function
  | Import_function (global, { params; result }) ->
      Format.fprintf ppf "extern %a %a(%a);@," pp_result result pp_global global
        (pp_commas pp_ty) params
  | Import_variable (global, ty) ->
      Format.fprintf ppf "extern %a %a;@," pp_ty ty pp_global global

let pp_variable ppf ({ symbol; ty; value } : variable) =
  Format.fprintf ppf "%a %a = %a;@," pp_ty ty pp_native symbol pp_constant value

(* The names of the members are not kept: a member is known by its place. *)
let pp_struct_declaration ppf ({ id; _ } : struct_) =
  Format.fprintf ppf "%a;@," pp_struct id

let pp_struct_definition ppf { id; members } =
  let pp_members ppf =
    List.iteri (fun index ty -> Format.fprintf ppf " %a c6_%d;" pp_ty ty index)
  in
  Format.fprintf ppf "%a {%a };@," pp_struct id pp_members members

let pp_function ppf { symbol; params; result; body } =
  Format.fprintf ppf "@,%a %a(%a) %a@," pp_result result pp_native symbol
    (pp_commas pp_declaration) params pp_block body

let pp_string ppf text =
  let pp_char ppf = function
    | ('"' | '\\') as c -> Format.fprintf ppf "\\%c" c
    | ' ' .. '~' as c -> Format.pp_print_char ppf c
    | c -> Format.fprintf ppf "\\%03o" (Char.code c)
  in
  Format.fprintf ppf "\"%a\"" (fun ppf -> String.iter (pp_char ppf)) text

let pp_all pp ppf list = List.iter (pp ppf) list

(* The margin is out of reach, so that lines break only where asked. *)
let emit { file; structs; imports; variables; functions } =
  let buffer = Buffer.create 1024 in
  let ppf = Format.formatter_of_buffer buffer in
  Format.pp_set_geometry ppf ~max_indent:100_000 ~margin:100_001;
  Format.fprintf ppf
    "static const char c6_file[] = %a;@.%s@.@[<v>%a%a%a%a%a@]@." pp_string file
    Prelude.text
    (pp_all pp_struct_declaration)
    structs
    (pp_all pp_struct_definition)
    structs (pp_all pp_import) imports (pp_all pp_variable) variables
    (pp_all pp_function) functions;
  Buffer.contents buffer

(* Stops the C compiler if its types are not those the program was checked
   with. *)
let pp_target ppf ({ char; int64; wchar } : Target.t) =
  let pp_same ppf (macro, ty) =
    Format.fprintf ppf
      "static_assert(_Generic((%s)0, %a: true, default: false));@\n" macro
      Integer.pp ty
  in
  Format.fprintf ppf
    "static_assert(sizeof(int) == 4 && sizeof(long) == 8);@\n\
     static_assert((char)-1 %s 0);@\n"
    (match char with Signed -> "<" | Unsigned -> ">");
  List.iter (pp_same ppf)
    [
      ("__SIZE_TYPE__", Integer.Ranked (Long, Unsigned));
      ("__INT64_TYPE__", Ranked (int64, Signed));
      ("__WCHAR_TYPE__", wchar);
    ]

let runtime target = Format.asprintf "%a%s" pp_target target Prelude.runtime

let entry_point ~main =
  Format.asprintf "extern int %a();\nint main(void) { return %a(); }\n"
    pp_native main pp_native main
