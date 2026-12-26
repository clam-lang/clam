open Core

let pp_struct ppf id =
  match Symbol.Body_id.name id with
  | Some name -> Format.pp_print_string ppf name
  | None -> Format.fprintf ppf "struct@%d" (Symbol.Body_id.start id)

let rec pp_ty ppf = function
  | Integer ty -> Integer.pp ppf ty
  | Floating ty -> Floating.pp ppf ty
  | Bool -> Format.pp_print_string ppf "bool"
  | Pointer ty -> Format.fprintf ppf "%a*" pp_ty ty
  | Void_pointer -> Format.pp_print_string ppf "void*"
  | Function_pointer -> Format.pp_print_string ppf "function*"
  | Struct id -> pp_struct ppf id
  | Array { element; length } ->
      Format.fprintf ppf "array(%a, %d)" pp_ty element length
  | Slice element -> Format.fprintf ppf "slice(%a)" pp_ty element

let pp_result ppf = function
  | Some ty -> pp_ty ppf ty
  | None -> Format.pp_print_string ppf "void"

let pp_global ppf = function
  | Native symbol -> Symbol.pp ppf symbol
  | C_symbol name -> Format.fprintf ppf "extern:%s" name
  | Header_function { name; _ } | Header_variable { name; _ } ->
      Format.fprintf ppf "header:%s" name

let pp_local ppf ({ index; name; _ } : local) =
  Format.fprintf ppf "%s.%d" (Option.value name ~default:"tmp") index

let pp_member ppf ({ index; name; _ } : member) =
  match name with
  | Some name -> Format.fprintf ppf ".%s" name
  | None -> Format.fprintf ppf ".%d" index

let pp_label ppf (Label index) = Format.fprintf ppf "L%d" index

let pp_commas pp =
  Format.pp_print_list
    ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
    pp

let rec pp_constant ppf = function
  | Integer_value { value; _ } -> Z.pp_print ppf value
  | Floating_value { value; _ } -> Floating.pp_value ppf value
  | Bool_value b -> Format.pp_print_bool ppf b
  | Null _ -> Format.pp_print_string ppf "null"
  | Function global -> Format.fprintf ppf "&%a" pp_global global
  | Address address -> pp_address ppf address
  | Text { units; _ } -> pp_units ppf units
  | Struct_value values | Array_value values ->
      Format.fprintf ppf "{%a}" (pp_commas pp_constant) values
  | Union_value { member; value } ->
      Format.fprintf ppf "{%a = %a}" pp_member member pp_constant value
  | Case_value { case; payload; _ } ->
      Format.fprintf ppf "{%a%a}" pp_member case
        (Format.pp_print_option (fun ppf ->
             Format.fprintf ppf " = %a" pp_constant))
        payload
  | Zero_value -> Format.pp_print_string ppf "zero"
  | Slice_value { elements = Unnamed values; length; _ } ->
      Format.fprintf ppf "slice({%a}, %d)" (pp_commas pp_constant) values length
  | Slice_value { elements = Starting_at address; length; _ } ->
      Format.fprintf ppf "slice(%a, %d)" pp_address address length
  | Slice_value { elements = Text_units units; length; _ } ->
      Format.fprintf ppf "slice(%a, %d)" pp_units units length

and pp_units ppf units =
  Format.fprintf ppf "text(%a)" (pp_commas Format.pp_print_int) units

and pp_address ppf { global; path } =
  let pp_step ppf = function
    | To_member member -> pp_member ppf member
    | To_element index -> Format.fprintf ppf "[%d]" index
  in
  Format.fprintf ppf "&%a%a" pp_global global
    (fun ppf -> List.iter (pp_step ppf))
    path

let position_text = function
  | Index -> "index"
  | Slice_end -> "slice_end"
  | Slice_start -> "slice_start"

let rec pp_expr ppf = function
  | Constant constant -> pp_constant ppf constant
  | Load place -> pp_place ppf place
  | Address_of place -> Format.fprintf ppf "&%a" pp_place place
  | Member_of { value; member; _ } ->
      Format.fprintf ppf "%a%a" pp_expr value pp_member member
  | Make_union { id; member; value } ->
      Format.fprintf ppf "%a{%a = %a}" pp_struct id pp_member member pp_expr
        value
  | Make_case { id; case; payload; _ } ->
      Format.fprintf ppf "%a{%a%a}" pp_struct id pp_member case
        (Format.pp_print_option (fun ppf -> Format.fprintf ppf " = %a" pp_expr))
        payload
  | Make_struct (id, values) ->
      Format.fprintf ppf "%a{%a}" pp_struct id (pp_commas pp_expr) values
  | Make_array { values; _ } ->
      Format.fprintf ppf "array{%a}" (pp_commas pp_expr) values
  | Zero ty -> Format.fprintf ppf "zero(%a)" pp_ty ty
  | Make_slice { pointer; length; _ } ->
      Format.fprintf ppf "slice{%a, %a}" pp_expr pointer pp_expr length
  | Pointer_to_nothing _ -> Format.pp_print_string ppf "nothing"
  | Slice_pointer slice -> Format.fprintf ppf "%a.ptr" pp_expr slice
  | Slice_length slice -> Format.fprintf ppf "%a.len" pp_expr slice
  | Check_position { kind; value; limit; _ } ->
      Format.fprintf ppf "%s(%a, %a)" (position_text kind) pp_expr value pp_expr
        limit
  | Assert_present { pointer; _ } ->
      Format.fprintf ppf "present(%a)" pp_expr pointer
  | Cast (ty, e) -> Format.fprintf ppf "cast(%a, %a)" pp_ty ty pp_expr e
  | Arith { op; lhs; rhs; _ } -> pp_infix ppf (Operator.arith_text op) lhs rhs
  | In_range { value; range; _ } ->
      Format.fprintf ppf "in_range(%a, %a)" pp_expr value Integer.pp_range range
  | Floating_to_integer { into; value; _ } ->
      Format.fprintf ppf "truncate(%a, %a)" Integer.pp into pp_expr value
  | Bit_not (_, e) -> Format.fprintf ppf "~%a" pp_expr e
  | Floating_arith { op; lhs; rhs; _ } ->
      pp_infix ppf (Floating.operator_text op) lhs rhs
  | Floating_negate e -> Format.fprintf ppf "-%a" pp_expr e
  | Compare (op, a, b) -> pp_infix ppf (Operator.compare_text op) a b
  | Is_nonzero e -> Format.fprintf ppf "nonzero(%a)" pp_expr e
  | Not e -> Format.fprintf ppf "!%a" pp_expr e
  | Select { condition; then_; else_ } ->
      Format.fprintf ppf "(%a ? %a : %a)" pp_expr condition pp_expr then_
        pp_expr else_

and pp_place ppf : place -> unit = function
  | Local local -> pp_local ppf local
  | Global { global; _ } -> pp_global ppf global
  | Deref e -> Format.fprintf ppf "(*%a)" pp_expr e
  | Member { place; member; _ } | Payload { place; member; _ } ->
      Format.fprintf ppf "%a%a" pp_place place pp_member member
  | Tag { place; _ } -> Format.fprintf ppf "tag(%a)" pp_place place
  | Element (place, index) ->
      Format.fprintf ppf "%a[%a]" pp_place place pp_expr index
  | Pointed_element (pointer, index) ->
      Format.fprintf ppf "%a[%a]" pp_expr pointer pp_expr index

and pp_infix ppf op a b = Format.fprintf ppf "(%a %s %a)" pp_expr a op pp_expr b

let pp_signature ppf { params; result; is_variadic } =
  Format.fprintf ppf "%a(%a%s)" pp_result result (pp_commas pp_ty) params
    (if is_variadic then ", ..." else "")

let pp_callee ppf = function
  | Direct global -> pp_global ppf global
  | Header_expression { text; gives = Value } ->
      Format.fprintf ppf "value[%s]" text
  | Header_expression { text; gives = Pointer_to_place } ->
      Format.fprintf ppf "place[%s]" text
  | Through { pointer; signature } ->
      Format.fprintf ppf "(%a as %a)" pp_expr pointer pp_signature signature

let pp_declared ppf (local : local) =
  Format.fprintf ppf "%a %a" pp_ty local.ty pp_local local

let rec pp_stmt ppf = function
  | Declare (local, None) -> pp_declared ppf local
  | Declare (local, Some e) ->
      Format.fprintf ppf "%a = %a" pp_declared local pp_expr e
  | Assign (place, e) -> Format.fprintf ppf "%a = %a" pp_place place pp_expr e
  | Read_volatile (local, place) ->
      Format.fprintf ppf "%a = volatile(%a)" pp_declared local pp_place place
  | Write_volatile (place, e) ->
      Format.fprintf ppf "volatile(%a) = %a" pp_place place pp_expr e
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
  | Fail { failure; _ } ->
      Format.fprintf ppf "fail %s"
        (match failure with
        | No_enumerator -> "no enumerator"
        | No_case -> "no case")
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
  Format.fprintf ppf "%a(%a)" pp_callee callee (pp_commas pp_expr) args

and pp_body ppf body =
  List.iter (Format.fprintf ppf "@;<0 2>@[<v>%a@]" pp_stmt) body

let pp_import ppf = function
  | Import_function (global, signature) ->
      Format.fprintf ppf "import %a: %a@," pp_global global pp_signature
        signature
  | Import_address global ->
      Format.fprintf ppf "import %a: function@," pp_global global
  | Import_variable (global, ty) ->
      Format.fprintf ppf "import %a: %a@," pp_global global pp_ty ty
  | Import_header _ -> ()

let pp_variable ppf ({ symbol; value; _ } : variable) =
  Format.fprintf ppf "%a = %a@," Symbol.pp symbol pp_constant value

let pp_function ppf { symbol; params; result; body } =
  Format.fprintf ppf "%a %a(%a)%a@," pp_result result Symbol.pp symbol
    (pp_commas pp_declared) params pp_body body

let pp_field ppf = function
  | Whole ty -> pp_ty ppf ty
  | Bits { ty; width } -> Format.fprintf ppf "%a : %d" pp_ty ty width
  | Padding { ty; width } -> Format.fprintf ppf "_ %a : %d" pp_ty ty width

let pp_struct_definition ppf { id; body; packing = _ } =
  match body with
  | Members members ->
      Format.fprintf ppf "%a {%a}@," pp_struct id (pp_commas pp_field) members
  | Alternatives members ->
      Format.fprintf ppf "%a one of {%a}@," pp_struct id (pp_commas pp_field)
        members
  | Cases { tag; payloads } ->
      let pp_payload =
        Format.pp_print_option
          ~none:(fun ppf () -> Format.pp_print_string ppf "void")
          pp_ty
      in
      Format.fprintf ppf "%a : %a {%a}@," pp_struct id Integer.pp tag
        (pp_commas pp_payload) payloads

let pp ppf { structs; imports; variables; functions; file = _; headers = _ } =
  let all pp ppf = List.iter (pp ppf) in
  let structs =
    Symbol.Body_id.Map.bindings structs
    |> List.map (fun (_, struct_) -> struct_)
  in
  Format.fprintf ppf "@[<v>%a%a%a%a@]" (all pp_struct_definition) structs
    (all pp_import) imports (all pp_variable) variables (all pp_function)
    functions
