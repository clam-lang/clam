open Core

let pp_struct ppf id =
  match Symbol.Struct_id.name id with
  | Some name -> Format.pp_print_string ppf name
  | None -> Format.fprintf ppf "struct@%d" (Symbol.Struct_id.start id)

let rec pp_ty ppf = function
  | Integer ty -> Integer.pp ppf ty
  | Bool -> Format.pp_print_string ppf "bool"
  | Pointer ty -> Format.fprintf ppf "%a*" pp_ty ty
  | Void_pointer -> Format.pp_print_string ppf "void*"
  | Struct id -> pp_struct ppf id

let pp_result ppf = function
  | Some ty -> pp_ty ppf ty
  | None -> Format.pp_print_string ppf "void"

let pp_global ppf = function
  | Native symbol -> Symbol.pp ppf symbol
  | C_symbol name -> Format.fprintf ppf "extern:%s" name

let pp_local ppf ({ index; name; _ } : local) =
  Format.fprintf ppf "%s.%d" name index

let pp_member ppf ({ name; _ } : member) = Format.fprintf ppf ".%s" name
let pp_label ppf (Label index) = Format.fprintf ppf "L%d" index

let pp_commas pp =
  Format.pp_print_list
    ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
    pp

let rec pp_constant ppf = function
  | Integer_value { value; _ } -> Z.pp_print ppf value
  | Bool_value b -> Format.pp_print_bool ppf b
  | Null -> Format.pp_print_string ppf "null"
  | Address { global; members } ->
      let pp_members ppf = List.iter (pp_member ppf) in
      Format.fprintf ppf "&%a%a" pp_global global pp_members members
  | Struct_value values ->
      Format.fprintf ppf "{%a}" (pp_commas pp_constant) values

let rec pp_expr ppf = function
  | Constant constant -> pp_constant ppf constant
  | Load place -> pp_place ppf place
  | Address_of place -> Format.fprintf ppf "&%a" pp_place place
  | Member_of (e, member) ->
      Format.fprintf ppf "%a%a" pp_expr e pp_member member
  | Make_struct (id, values) ->
      Format.fprintf ppf "%a{%a}" pp_struct id (pp_commas pp_expr) values
  | Assert_present { pointer; _ } ->
      Format.fprintf ppf "present(%a)" pp_expr pointer
  | Cast (ty, e) -> Format.fprintf ppf "cast(%a, %a)" pp_ty ty pp_expr e
  | Arith { op; lhs; rhs; _ } -> pp_infix ppf (Operator.arith_text op) lhs rhs
  | Narrow { into; value; _ } ->
      Format.fprintf ppf "narrow(%a, %a)" Integer.pp into pp_expr value
  | Bit_not (_, e) -> Format.fprintf ppf "~%a" pp_expr e
  | Compare (op, a, b) -> pp_infix ppf (Operator.compare_text op) a b
  | Is_nonzero e -> Format.fprintf ppf "nonzero(%a)" pp_expr e
  | Not e -> Format.fprintf ppf "!%a" pp_expr e
  | Select { condition; then_; else_ } ->
      Format.fprintf ppf "(%a ? %a : %a)" pp_expr condition pp_expr then_
        pp_expr else_

and pp_place ppf : place -> unit = function
  | Local local -> pp_local ppf local
  | Global global -> pp_global ppf global
  | Deref e -> Format.fprintf ppf "(*%a)" pp_expr e
  | Member (place, member) ->
      Format.fprintf ppf "%a%a" pp_place place pp_member member

and pp_infix ppf op a b = Format.fprintf ppf "(%a %s %a)" pp_expr a op pp_expr b

let pp_declared ppf (local : local) =
  Format.fprintf ppf "%a %a" pp_ty local.ty pp_local local

let rec pp_stmt ppf = function
  | Declare (local, None) -> pp_declared ppf local
  | Declare (local, Some e) ->
      Format.fprintf ppf "%a = %a" pp_declared local pp_expr e
  | Assign (place, e) -> Format.fprintf ppf "%a = %a" pp_place place pp_expr e
  | Call { result = None; callee; args } -> pp_call ppf callee args
  | Call { result = Some local; callee; args } ->
      Format.fprintf ppf "%a = " pp_declared local;
      pp_call ppf callee args
  | Discard e -> Format.fprintf ppf "discard %a" pp_expr e
  | If { condition; then_; else_ } ->
      Format.fprintf ppf "if %a%a@,else%a" pp_expr condition pp_body then_
        pp_body else_
  | Loop { label; body } ->
      Format.fprintf ppf "loop %a%a" pp_label label pp_body body
  | Break label -> Format.fprintf ppf "break %a" pp_label label
  | Block body -> Format.fprintf ppf "block%a" pp_body body
  | Labeled (label, body) ->
      Format.fprintf ppf "block %a%a" pp_label label pp_body body
  | Switch { value; cases; default } ->
      let pp_case ppf (constants, label) =
        Format.fprintf ppf "@;<0 2>%a: break %a" (pp_commas pp_constant)
          constants pp_label label
      in
      Format.fprintf ppf "switch %a%a@;<0 2>default: break %a" pp_expr value
        (Format.pp_print_list ~pp_sep:(fun _ () -> ()) pp_case)
        cases pp_label default
  | Return None -> Format.pp_print_string ppf "return"
  | Return (Some e) -> Format.fprintf ppf "return %a" pp_expr e

and pp_call ppf callee args =
  Format.fprintf ppf "%a(%a)" pp_global callee (pp_commas pp_expr) args

and pp_body ppf body =
  List.iter (Format.fprintf ppf "@;<0 2>@[<v>%a@]" pp_stmt) body

let pp_import ppf = function
  | Import_function (global, { params; result }) ->
      Format.fprintf ppf "import %a: %a(%a)@," pp_global global pp_result result
        (pp_commas pp_ty) params
  | Import_variable (global, ty) ->
      Format.fprintf ppf "import %a: %a@," pp_global global pp_ty ty

let pp_variable ppf ({ symbol; value; _ } : variable) =
  Format.fprintf ppf "%a = %a@," Symbol.pp symbol pp_constant value

let pp_function ppf { symbol; params; result; body } =
  Format.fprintf ppf "%a %a(%a)%a@," pp_result result Symbol.pp symbol
    (pp_commas pp_declared) params pp_body body

let pp_struct_definition ppf { id; members } =
  Format.fprintf ppf "%a {%a}@," pp_struct id (pp_commas pp_ty) members

let pp ppf { structs; imports; variables; functions; file = _ } =
  let all pp ppf = List.iter (pp ppf) in
  Format.fprintf ppf "@[<v>%a%a%a%a@]" (all pp_struct_definition) structs
    (all pp_import) imports (all pp_variable) variables (all pp_function)
    functions
