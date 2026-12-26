open Core
module Names = Set.Make (String)

(* A name that several things have is written with a number, so that a plain one
   always means the only thing with that name. *)
type naming =
  | Numbered  (** every one: what else has the name is not known *)
  | Repeated of repeated

and repeated = { types : Names.t; globals : Names.t; locals : Names.t }

let is_repeated name = function
  | Numbered -> true
  | Repeated { locals; _ } -> Names.mem name locals

let pp_commas pp =
  Format.pp_print_list
    ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
    pp

(* Types *)

(* The number is where the body is in its file. *)
let pp_numbered_adt ppf id =
  Format.fprintf ppf "%s@%d"
    (Symbol.Body_id.name id |> Option.value ~default:"struct")
    (Symbol.Body_id.start id)

(* One with no name in the source always has the number. *)
let adt_name id =
  match Symbol.Body_id.name id with
  | Some name -> name
  | None -> Format.asprintf "%a" pp_numbered_adt id

let pp_adt naming ppf id =
  let name = adt_name id in
  match naming with
  | Numbered -> pp_numbered_adt ppf id
  | Repeated { types; _ } when Names.mem name types ->
      Format.fprintf ppf "%s::%a"
        (Symbol.Module_id.name (Symbol.Body_id.module_ id))
        pp_numbered_adt id
  | Repeated _ -> Format.pp_print_string ppf name

(* It is always from another module, so the module is always written. *)
let pp_abstract naming ppf symbol =
  let pp_name ppf =
    match naming with
    | Numbered -> Symbol.pp ppf symbol
    | Repeated _ -> Format.pp_print_string ppf (Symbol.name symbol)
  in
  Format.fprintf ppf "%s::%t"
    (Symbol.Module_id.name (Symbol.module_ symbol))
    pp_name

(* Adjacent brackets are written outermost first, as in Clam. *)
let rec pp_ty naming ppf = function
  | Integer ty -> Integer.pp ppf ty
  | Floating ty -> Floating.pp ppf ty
  | Bool -> Format.pp_print_string ppf "bool"
  | Pointer ty -> Format.fprintf ppf "%a*" (pp_ty naming) ty
  | Void -> Format.pp_print_string ppf "void"
  | Function_pointer signature ->
      Format.fprintf ppf "%a%a*" (pp_ty naming) signature.result
        (pp_params naming) signature
  | Adt id -> pp_adt naming ppf id
  | Abstract symbol -> pp_abstract naming ppf symbol
  | (Array _ | Slice _) as ty ->
      Format.fprintf ppf "%a%a" (pp_ty naming) (innermost ty) pp_brackets ty

and pp_params naming ppf { params; is_variadic; result = _ } =
  Format.fprintf ppf "(%a%s)"
    (pp_commas (pp_ty naming))
    params
    (if is_variadic then ", ..." else "")

and innermost = function
  | Array { element; _ } | Slice element -> innermost element
  | ( Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
    | Adt _ | Abstract _ ) as ty ->
      ty

and pp_brackets ppf = function
  | Array { element; length } ->
      Format.fprintf ppf "[%d]%a" length pp_brackets element
  | Slice element -> Format.fprintf ppf "[]%a" pp_brackets element
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Adt _ | Abstract _ ->
      ()

(* Names *)

(* The number is that in the module, so another module can have the same one. *)
let pp_symbol naming ppf symbol =
  let name = Symbol.name symbol in
  match naming with
  | Numbered -> Symbol.pp ppf symbol
  | Repeated { globals; _ } when Names.mem name globals ->
      Format.fprintf ppf "%s::%a"
        (Symbol.Module_id.name (Symbol.module_ symbol))
        Symbol.pp symbol
  | Repeated _ -> Format.pp_print_string ppf name

let pp_global naming ppf = function
  | Native symbol -> pp_symbol naming ppf symbol
  | C_symbol name -> Format.fprintf ppf "extern::%s" name
  | Header_function { name; _ } | Header_variable { name; _ } ->
      Format.fprintf ppf "header::%s" name

let pp_local naming ppf ({ index; name; _ } : local) =
  match name with
  | None -> Format.fprintf ppf "%%%d" index
  | Some name when is_repeated name naming ->
      Format.fprintf ppf "%s%%%d" name index
  | Some name -> Format.pp_print_string ppf name

let pp_declared naming ppf (local : local) =
  Format.fprintf ppf "%a %a" (pp_ty naming) local.ty (pp_local naming) local

let pp_member_name ppf ({ index; name; _ } : member) =
  match name with
  | Some name -> Format.pp_print_string ppf name
  | None -> Format.fprintf ppf "_%d" index

let pp_member ppf = Format.fprintf ppf ".%a" pp_member_name
let pp_label ppf (Label index) = Format.fprintf ppf "l%d" index

(* Constants *)

(* Each escape has all the digits that it can have, so that the unit after it is
   never read as one more. *)
let pp_unit ppf unit =
  match Char.chr unit with
  | '\n' -> Format.pp_print_string ppf {|\n|}
  | ('"' | '\\') as c -> Format.fprintf ppf {|\%c|} c
  | ' ' .. '~' as c -> Format.pp_print_char ppf c
  | _ -> Format.fprintf ppf {|\%03o|} unit
  | exception Invalid_argument _ -> Format.fprintf ppf {|\U%08X|} unit

let pp_units ppf units =
  Format.fprintf ppf {|c"%a"|} (fun ppf -> List.iter (pp_unit ppf)) units

let pp_slice pp_pointer pointer pp_length ppf length =
  Format.fprintf ppf "{.ptr = %a, .len = %a}" pp_pointer pointer pp_length
    length

(* Where a path has led to: a place, or what a pointer that was cast points to. *)
type reached =
  | At of (Format.formatter -> unit)
  | Behind of (Format.formatter -> unit)

let pp_address naming ppf { global; path } =
  let pp_pointer ppf = function
    | At pp_place -> Format.fprintf ppf "&%t" pp_place
    | Behind pp -> pp ppf
  in
  let step reached = function
    | As ty ->
        Behind
          (fun ppf ->
            Format.fprintf ppf "(%a)%a" (pp_ty naming) (Pointer ty) pp_pointer
              reached)
    | To_member member ->
        At
          (fun ppf ->
            match reached with
            | At pp_place -> Format.fprintf ppf "%t%a" pp_place pp_member member
            | Behind pp ->
                Format.fprintf ppf "(%t)->%a" pp pp_member_name member)
    | To_element index ->
        At
          (fun ppf ->
            match reached with
            | At pp_place -> Format.fprintf ppf "%t[%d]" pp_place index
            | Behind pp -> Format.fprintf ppf "(*%t)[%d]" pp index)
  in
  path
  |> List.fold ~init:(At (fun ppf -> pp_global naming ppf global)) step
  |> pp_pointer ppf

(* Only where it was cast. *)
let pp_cast naming ppf ~from ~into =
  if from <> into then Format.fprintf ppf "(%a)" (pp_ty naming) into

let rec pp_constant naming ppf = function
  | Integer_value { value; _ } -> Z.pp_print ppf value
  | Floating_value { value; _ } -> Floating.pp_value ppf value
  | Bool_value b -> Format.pp_print_bool ppf b
  | Null _ -> Format.pp_print_string ppf "nullptr"
  | Function { global; signature; ty } ->
      pp_cast naming ppf ~from:(Function_pointer signature) ~into:ty;
      Format.fprintf ppf "&%a" (pp_global naming) global
  | Address address -> pp_address naming ppf address
  | Text { element; units; ty } ->
      pp_cast naming ppf ~from:(Pointer (Integer element)) ~into:ty;
      pp_units ppf units
  | Struct_value values | Array_value values ->
      Format.fprintf ppf "{%a}" (pp_commas (pp_constant naming)) values
  | Union_value { member; value } ->
      Format.fprintf ppf "{%a = %a}" pp_member member (pp_constant naming) value
  | Case_value { case; payload; _ } ->
      Format.fprintf ppf "{%a = %a}" pp_member case (pp_constant naming) payload
  | Zero_value -> Format.pp_print_string ppf "{}"
  | Slice_value { elements; length; _ } ->
      pp_slice (pp_elements naming) elements Format.pp_print_int ppf length

and pp_elements naming ppf = function
  | Unnamed values ->
      Format.fprintf ppf "{%a}" (pp_commas (pp_constant naming)) values
  | Starting_at address -> pp_address naming ppf address
  | Text_units units -> pp_units ppf units

(* Expressions *)

(** How tightly the outermost operator holds its operands, the loosest first. *)
type level = Infix | Prefix | Postfix

let constant_level = function
  | Integer_value { value; _ } when Z.sign value < 0 -> Prefix
  | Function _ | Address _ -> Prefix
  | Integer_value _ | Floating_value _ | Bool_value _ | Null _ | Text _
  | Struct_value _ | Union_value _ | Case_value _ | Array_value _ | Zero_value
  | Slice_value _ ->
      Postfix

let place_level : place -> level = function
  | Deref _ -> Prefix
  | Local _ | Global _ | Member _ | Tag _ | Payload _ | Element _
  | Pointed_element _ ->
      Postfix

let expr_level = function
  | Constant constant -> constant_level constant
  | Load place -> place_level place
  | Arith _ | Floating_arith _ | Compare _ | Select _ -> Infix
  | Address_of _ | Cast _ | Bit_not _ | Floating_negate _ | Not _ -> Prefix
  | Member_of _ | Make_struct _ | Make_union _ | Make_case _ | Make_array _
  | Zero _ | Make_slice _ | Pointer_to_nothing _ | Slice_pointer _
  | Slice_length _ | Check_position _ | In_range _ | Floating_to_integer _
  | Assert_present _ ->
      Postfix

let pp_parenthesized pp ppf = Format.fprintf ppf "(%a)" pp

let position_text = function
  | Index -> "#index"
  | Slice_end -> "#slice_end"
  | Slice_start -> "#slice_start"

let rec pp_expr naming ppf = function
  | Constant constant -> pp_constant naming ppf constant
  | Load place -> pp_place naming ppf place
  | Address_of place -> Format.fprintf ppf "&%a" (pp_place naming) place
  | Member_of { value; member; _ } ->
      Format.fprintf ppf "%a%a"
        (pp_operand Postfix naming)
        value pp_member member
  | Make_union { id; member; value } ->
      Format.fprintf ppf "(%a){%a = %a}" (pp_adt naming) id pp_member member
        (pp_expr naming) value
  | Make_case { id; case; payload; _ } ->
      Format.fprintf ppf "(%a){%a = %a}" (pp_adt naming) id pp_member case
        (pp_expr naming) payload
  | Make_struct (id, values) ->
      Format.fprintf ppf "(%a){%a}" (pp_adt naming) id (pp_exprs naming) values
  | Make_array { element; values } ->
      let ty = Array { element; length = List.length values } in
      Format.fprintf ppf "(%a){%a}" (pp_ty naming) ty (pp_exprs naming) values
  | Zero ty -> Format.fprintf ppf "(%a){}" (pp_ty naming) ty
  | Make_slice { element; pointer; length } ->
      Format.fprintf ppf "(%a)%a" (pp_ty naming) (Slice element)
        (pp_slice (pp_expr naming) pointer (pp_expr naming))
        length
  | Pointer_to_nothing _ -> Format.pp_print_string ppf "#nothing"
  | Slice_pointer slice ->
      Format.fprintf ppf "%a.ptr" (pp_operand Postfix naming) slice
  | Slice_length slice ->
      Format.fprintf ppf "%a.len" (pp_operand Postfix naming) slice
  | Check_position { kind; value; limit; _ } ->
      Format.fprintf ppf "%s(%a)" (position_text kind) (pp_exprs naming)
        [ value; limit ]
  | Assert_present { pointer; _ } ->
      Format.fprintf ppf "%a!" (pp_operand Postfix naming) pointer
  | Cast (ty, e) ->
      Format.fprintf ppf "(%a)%a" (pp_ty naming) ty (pp_operand Prefix naming) e
  | Arith { op; lhs; rhs; _ } ->
      pp_infix naming ppf (Operator.arith_text op) lhs rhs
  | In_range { value; range; _ } ->
      let { Integer.from; to_ } = range in
      Format.fprintf ppf "#in_range(%a, %a, %a)" (pp_expr naming) value
        Z.pp_print from Z.pp_print to_
  | Floating_to_integer { into; value; _ } ->
      Format.fprintf ppf "#truncate(%a, %a)" Integer.pp into (pp_expr naming)
        value
  | Bit_not (_, e) -> Format.fprintf ppf "~%a" (pp_operand Prefix naming) e
  | Floating_arith { op; lhs; rhs; _ } ->
      pp_infix naming ppf (Floating.operator_text op) lhs rhs
  | Floating_negate e -> Format.fprintf ppf "-%a" (pp_operand Postfix naming) e
  | Compare (op, a, b) -> pp_infix naming ppf (Operator.compare_text op) a b
  | Not e -> Format.fprintf ppf "!%a" (pp_operand Prefix naming) e
  | Select { condition; then_; else_ } ->
      let pp_operand = pp_operand Prefix naming in
      Format.fprintf ppf "%a ? %a : %a" pp_operand condition pp_operand then_
        pp_operand else_

and pp_exprs naming = pp_commas (pp_expr naming)

(* In parentheses if its own operator is looser than what it is an operand of. *)
and pp_operand level naming ppf e =
  if expr_level e < level then pp_parenthesized (pp_expr naming) ppf e
  else pp_expr naming ppf e

and pp_place naming ppf : place -> unit = function
  | Local local -> pp_local naming ppf local
  | Global { global; _ } -> pp_global naming ppf global
  | Deref e -> Format.fprintf ppf "*%a" (pp_operand Prefix naming) e
  | Member { place = Deref pointer; member; _ }
  | Payload { place = Deref pointer; member; _ } ->
      Format.fprintf ppf "%a->%a"
        (pp_operand Postfix naming)
        pointer pp_member_name member
  | Member { place; member; _ } | Payload { place; member; _ } ->
      Format.fprintf ppf "%a%a" (pp_outer naming) place pp_member member
  | Tag { place; _ } -> Format.fprintf ppf "#tag(%a)" (pp_place naming) place
  | Element (place, index) ->
      Format.fprintf ppf "%a[%a]" (pp_outer naming) place (pp_expr naming) index
  | Pointed_element (pointer, index) ->
      Format.fprintf ppf "%a[%a]"
        (pp_operand Postfix naming)
        pointer (pp_expr naming) index

(* A place that another one is part of. *)
and pp_outer naming ppf place =
  if place_level place < Postfix then
    pp_parenthesized (pp_place naming) ppf place
  else pp_place naming ppf place

and pp_infix naming ppf op a b =
  Format.fprintf ppf "%a %s %a" (pp_operand Prefix naming) a op
    (pp_operand Prefix naming) b

(* Statements *)

let pp_callee naming ppf = function
  | Direct global -> pp_global naming ppf global
  | Header_expression { text; gives = Value } ->
      Format.fprintf ppf "#value(%S)" text
  | Header_expression { text; gives = Pointer_to_place } ->
      Format.fprintf ppf "#place(%S)" text
  | Through pointer -> pp_operand Postfix naming ppf pointer

let failure_text = function
  | No_enumerator -> "no enumerator"
  | No_case -> "no case"

let has_body = function
  | If _ | Loop _ | Labeled _ | Switch _ | Block _ -> true
  | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Call _
  | Discard _ | Break _ | Fail _ | Return _ ->
      false

(* At most one statement, with no others in it. *)
let is_short = function
  | [] -> true
  | [ only ] -> not (has_body only)
  | _ :: _ :: _ -> false

let rec pp_stmt naming ppf = function
  | Declare (local, None) -> Format.fprintf ppf "%a;" (pp_declared naming) local
  | Declare (local, Some e) ->
      Format.fprintf ppf "%a = %a;" (pp_declared naming) local (pp_expr naming)
        e
  | Assign (place, e) ->
      Format.fprintf ppf "%a = %a;" (pp_place naming) place (pp_expr naming) e
  | Read_volatile (local, place) ->
      Format.fprintf ppf "%a = read volatile %a;" (pp_declared naming) local
        (pp_place naming) place
  | Write_volatile (place, e) ->
      Format.fprintf ppf "write volatile %a = %a;" (pp_place naming) place
        (pp_expr naming) e
  | Call { result; callee; args } ->
      let pp_result =
        Format.pp_print_option (fun ppf ->
            Format.fprintf ppf "%a = " (pp_declared naming))
      in
      Format.fprintf ppf "%a%a(%a);" pp_result result (pp_callee naming) callee
        (pp_exprs naming) args
  | Discard e -> Format.fprintf ppf "#discard(%a);" (pp_expr naming) e
  | If { condition; then_; else_ } ->
      let pp_arm =
        if is_short then_ && is_short else_ then pp_short else pp_body
      in
      Format.fprintf ppf "if (%a) %a%a" (pp_expr naming) condition
        (pp_arm naming) then_ (pp_else pp_arm naming) else_
  | Loop { label; body } ->
      Format.fprintf ppf "%a: loop %a" pp_label label (pp_body naming) body
  | Labeled (label, body) ->
      Format.fprintf ppf "%a: %a" pp_label label (pp_body naming) body
  | Break label -> Format.fprintf ppf "break %a;" pp_label label
  | Fail { failure; _ } ->
      Format.fprintf ppf "#fail \"%s\";" (failure_text failure)
  | Block body -> pp_body naming ppf body
  | Switch { value; cases; default } -> pp_switch naming ppf value cases default
  | Return (Zero Void) -> Format.pp_print_string ppf "return;"
  | Return e -> Format.fprintf ppf "return %a;" (pp_expr naming) e

and pp_body naming ppf = function
  | [] -> Format.pp_print_string ppf "{}"
  | body ->
      let pp_line ppf =
        Format.fprintf ppf "@;<0 2>@[<v>%a@]" (pp_stmt naming)
      in
      Format.fprintf ppf "{%a@,}" (fun ppf -> List.iter (pp_line ppf)) body

(* On one line. *)
and pp_short naming ppf = function
  | [] -> Format.pp_print_string ppf "{}"
  | body ->
      Format.fprintf ppf "{ %a }"
        (Format.pp_print_list ~pp_sep:Format.pp_print_space (pp_stmt naming))
        body

and pp_else pp_arm naming ppf = function
  | [] -> ()
  | [ (If _ as next) ] -> Format.fprintf ppf " else %a" (pp_stmt naming) next
  | body -> Format.fprintf ppf " else %a" (pp_arm naming) body

and pp_switch naming ppf value cases default =
  let pp_constant ppf = Format.fprintf ppf "case %a: " (pp_constant naming) in
  let pp_case ppf (constants, label) =
    Format.fprintf ppf "@;<0 2>%abreak %a;"
      (fun ppf -> List.iter (pp_constant ppf))
      constants pp_label label
  in
  Format.fprintf ppf "switch (%a) {%a@;<0 2>default: break %a;@,}"
    (pp_expr naming) value
    (fun ppf -> List.iter (pp_case ppf))
    cases pp_label default

(* The module *)

let repeated names =
  let add (seen, repeated) name =
    if Names.mem name seen then (seen, Names.add name repeated)
    else (Names.add name seen, repeated)
  in
  let _, repeated = List.fold ~init:(Names.empty, Names.empty) add names in
  repeated

let rec declared stmts = List.concat_map declared_by stmts

and declared_by = function
  | Declare (local, _) | Read_volatile (local, _) -> [ local ]
  | Call { result; _ } -> Option.to_list result
  | If { then_; else_; _ } -> declared then_ @ declared else_
  | Loop { body; _ } | Labeled (_, body) | Block body -> declared body
  | Assign _ | Write_volatile _ | Discard _ | Break _ | Switch _ | Fail _
  | Return _ ->
      []

let imported = function
  | Import_function (global, _) | Import_variable (global, _) -> Some global
  | Import_header _ -> None

let native = function
  | Native symbol -> Some symbol
  | C_symbol _ | Header_function _ | Header_variable _ -> None

(* Every function and variable is among the imports, defined here or not. *)
let global_names imports =
  imports
  |> List.filter_map (fun import -> imported import |> Option.and_then native)
  |> List.map Symbol.name

let pp_import naming ppf = function
  | Import_function (global, signature) ->
      Format.fprintf ppf "import %a %a%a;" (pp_ty naming) signature.result
        (pp_global naming) global (pp_params naming) signature
  | Import_variable (global, ty) ->
      Format.fprintf ppf "import %a %a;" (pp_ty naming) ty (pp_global naming)
        global
  | Import_header _ -> ()

let pp_variable naming ppf ({ symbol; ty; value } : variable) =
  Format.fprintf ppf "%a %a = %a;" (pp_ty naming) ty (pp_symbol naming) symbol
    (pp_constant naming) value

let pp_function module_ globals ppf { symbol; params; result; body } =
  let locals = params @ declared body in
  let names = List.filter_map (fun ({ name; _ } : local) -> name) locals in
  let naming =
    Repeated
      {
        module_ with
        locals = repeated (names @ List.sort_uniq String.compare globals);
      }
  in
  Format.fprintf ppf "%a %a(%a) %a" (pp_ty naming) result (pp_symbol naming)
    symbol
    (pp_commas (pp_declared naming))
    params (pp_body naming) body

let pp_field naming ppf = function
  | Whole ty -> pp_ty naming ppf ty
  | Bits { ty; width } -> Format.fprintf ppf "%a : %d" (pp_ty naming) ty width
  | Padding { ty; width } ->
      Format.fprintf ppf "%a _ : %d" (pp_ty naming) ty width

let pp_adt_definition naming ppf { id; body; packing = _ } =
  let pp_members pp ppf = List.iter (Format.fprintf ppf "%a; " pp) in
  match body with
  | Struct members ->
      Format.fprintf ppf "type %a = struct { %a};" (pp_adt naming) id
        (pp_members (pp_field naming))
        members
  | Union members ->
      Format.fprintf ppf "type %a = union { %a};" (pp_adt naming) id
        (pp_members (pp_field naming))
        members
  | Enum_union { tag; payloads } ->
      Format.fprintf ppf "type %a = enum union : %a { %a};" (pp_adt naming) id
        Integer.pp tag
        (pp_members (pp_ty naming))
        payloads

let pp ppf { adts; imports; variables; functions; file = _; headers = _ } =
  let globals = global_names imports in
  let adts =
    Symbol.Body_id.Map.bindings adts |> List.map (fun (_, adt) -> adt)
  in
  let types = List.map (fun ({ id; _ } : adt) -> adt_name id) adts in
  let module_ =
    { types = repeated types; globals = repeated globals; locals = Names.empty }
  in
  let naming = Repeated module_ in
  let defined =
    List.map (fun ({ symbol; _ } : variable) -> symbol) variables
    @ List.map (fun ({ symbol; _ } : fn) -> symbol) functions
    |> Symbol.Set.of_list
  in
  let is_from_elsewhere import =
    match imported import with
    | Some (Native symbol) -> not (Symbol.Set.mem symbol defined)
    | Some (C_symbol _ | Header_function _ | Header_variable _) -> true
    | None -> false
  in
  let imports = List.filter is_from_elsewhere imports in
  let lines pp = function
    | [] -> []
    | items -> [ (fun ppf -> Format.pp_print_list pp ppf items) ]
  in
  let groups =
    lines (pp_adt_definition naming) adts
    @ lines (pp_import naming) imports
    @ lines (pp_variable naming) variables
    @ List.map (fun f ppf -> pp_function module_ globals ppf f) functions
  in
  let pp_sep ppf () = Format.fprintf ppf "@,@," in
  Format.fprintf ppf "@[<v>%a@]"
    (Format.pp_print_list ~pp_sep (fun ppf group -> group ppf))
    groups

let pp_ty = pp_ty Numbered
let pp_constant = pp_constant Numbered
let pp_expr = pp_expr Numbered
let pp_place = pp_place Numbered
let pp_stmt ppf = Format.fprintf ppf "@[<v>%a@]" (pp_stmt Numbered)
