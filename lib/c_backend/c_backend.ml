open Core

(* Every name made here starts with `c6_`, so none is a C keyword or a C
   symbol the program uses. *)

(* The module's path tells apart two modules whose files have one name. *)
let pp_native ppf symbol =
  let id = Symbol.module_ symbol in
  let hash = Symbol.Module_id.path id |> Digest.string |> Digest.to_hex in
  Format.fprintf ppf "c6_%s_%s_%s"
    (String.map
       (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9') as c -> c | _ -> '_')
       (Symbol.Module_id.name id))
    (String.take 8 hash) (Symbol.name symbol)

let pp_global ppf = function
  | Native symbol -> pp_native ppf symbol
  | C_symbol name -> Format.pp_print_string ppf name

let pp_local ppf { index; name; _ } = Format.fprintf ppf "c6_%d_%s" index name
let pp_label ppf (Label index) = Format.fprintf ppf "c6_end_%d" index

let pp_ty ppf ty =
  Format.pp_print_string ppf (match ty with Int32 -> "int" | Bool -> "bool")

let pp_result ppf = function
  | Some ty -> pp_ty ppf ty
  | None -> Format.pp_print_string ppf "void"

let pp_commas pp ppf list =
  let pp_sep ppf () = Format.pp_print_string ppf ", " in
  Format.pp_print_list ~pp_sep pp ppf list

(* C has no negative constants, so its smallest `int` is written as a sum. *)
let pp_constant ppf = function
  | Bool_value b -> Format.pp_print_bool ppf b
  | Int32_value n when n = -0x8000_0000 ->
      Format.pp_print_string ppf "(-2147483647 - 1)"
  | Int32_value n when n < 0 -> Format.fprintf ppf "(%d)" n
  | Int32_value n -> Format.pp_print_int ppf n

type spelling = Infix of string | Helper of string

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

let rec pp_expr ppf = function
  | Constant constant -> pp_constant ppf constant
  | Local local -> pp_local ppf local
  | Global global -> pp_global ppf global
  | Arith (op, a, b) -> pp_arith ppf (spelling op) a b
  | Bit_not e -> Format.fprintf ppf "(~%a)" pp_expr e
  | Compare (op, a, b) ->
      Format.fprintf ppf "(%a %s %a)" pp_expr a (Operator.compare_text op)
        pp_expr b
  | Is_nonzero e -> Format.fprintf ppf "(%a != 0)" pp_expr e
  | Not e -> Format.fprintf ppf "(!%a)" pp_expr e
  | Select { condition; then_; else_ } ->
      Format.fprintf ppf "(%a ? %a : %a)" pp_expr condition pp_expr then_
        pp_expr else_

and pp_arith ppf spelling a b =
  match spelling with
  | Infix text -> Format.fprintf ppf "(%a %s %a)" pp_expr a text pp_expr b
  | Helper name -> Format.fprintf ppf "%s(%a, %a)" name pp_expr a pp_expr b

let pp_place ppf = function
  | Local_place local -> pp_local ppf local
  | Global_place global -> pp_global ppf global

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

let pp_variable ppf ({ symbol; value } : variable) =
  let ty = match value with Int32_value _ -> Int32 | Bool_value _ -> Bool in
  Format.fprintf ppf "%a %a = %a;@," pp_ty ty pp_native symbol pp_constant value

let pp_function ppf { symbol; params; result; body } =
  Format.fprintf ppf "@,%a %a(%a) %a@," pp_result result pp_native symbol
    (pp_commas pp_declaration) params pp_block body

let pp_all pp ppf list = List.iter (pp ppf) list

(* The margin is out of reach, so that lines break only where asked. *)
let emit { imports; variables; functions } =
  let buffer = Buffer.create 1024 in
  let ppf = Format.formatter_of_buffer buffer in
  Format.pp_set_geometry ppf ~max_indent:100_000 ~margin:100_001;
  Format.fprintf ppf "%s@.@[<v>%a%a%a@]@." Prelude.text (pp_all pp_import)
    imports (pp_all pp_variable) variables (pp_all pp_function) functions;
  Buffer.contents buffer

let runtime = Prelude.runtime

let entry_point ~main =
  Format.asprintf "extern int %a();\nint main(void) { return %a(); }\n"
    pp_native main pp_native main
