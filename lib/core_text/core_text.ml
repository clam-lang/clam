open Core
module Names = Set.Make (String)

(* A name that several things have is written with a number, so that a plain one
   always means the only thing with that name. In `x + y%1`, `x` is the only `x`
   and there is another `y`. *)
type naming =
  | Numbered  (** every one: what else has the name is not known *)
  | Qualified  (** none, but with its module, as the errors of Clam do *)
  | Repeated of repeated

and repeated = { types : Names.t; globals : Names.t; locals : Names.t }

let is_repeated name = function
  | Numbered -> true
  | Qualified -> false
  | Repeated { locals; _ } -> Names.mem name locals

let pp_commas pp =
  Format.pp_print_list
    ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
    pp

(* Types *)

let pp_arguments ppf ({ arguments; _ } : Symbol.Application.t) =
  arguments
  |> List.map
       (Symbol.Application.argument_text ~file_name:Symbol.Named_file.name)
  |> String.concat "," |> Format.fprintf ppf "<%s>"

(* The number is where the body is in its file, or its key for one of C. If that
   is in a functor, the arguments are needed too. *)
let pp_position ppf : Symbol.Body_id.position -> unit = function
  | Written { start; place = _ } -> Source.Offset.pp ppf start
  | C_declaration record ->
      Format.fprintf ppf "(%a)" Symbol.C_key.pp_record record

let pp_numbered_adt ppf id =
  Format.fprintf ppf "%s@%a%a"
    (Symbol.Body_id.name id |> Option.value ~default:"struct")
    pp_position
    (Symbol.Body_id.position id)
    (Format.pp_print_option pp_arguments)
    (Symbol.Body_id.application id)

(* One with no name in the source always has the number. *)
let adt_name id =
  match Symbol.Body_id.name id with
  | Some name -> name
  | None -> Format.asprintf "%a" pp_numbered_adt id

let pp_qualified_adt ppf id =
  Symbol.Module_id.name (Symbol.Body_id.module_id id)
  :: Symbol.Owner.path (Symbol.Body_id.owner id)
  @ [ Symbol.Body_id.name id |> Option.value ~default:"(unnamed)" ]
  |> String.concat "::" |> Format.pp_print_string ppf

let pp_adt naming ppf id =
  let name = adt_name id in
  match naming with
  | Numbered -> pp_numbered_adt ppf id
  | Qualified -> pp_qualified_adt ppf id
  | Repeated { types; _ } when Names.mem name types ->
      Format.fprintf ppf "%s::%a"
        (Symbol.Module_id.name (Symbol.Body_id.module_id id))
        pp_numbered_adt id
  | Repeated _ -> Format.pp_print_string ppf name

(* It is always from another module, so the module is always written. *)
let pp_abstract naming ppf symbol =
  let pp_name ppf =
    match naming with
    | Numbered -> Symbol.pp ppf symbol
    | Qualified | Repeated _ -> Format.pp_print_string ppf (Symbol.name symbol)
  in
  Format.fprintf ppf "%s::%t"
    (Symbol.Module_id.name (Symbol.module_id symbol))
    pp_name

type bracket = Fixed of int | Unknown_length

(* The brackets after an element, the outermost first, as in Clam. `int[2][3]`
   is an array of 2 arrays of 3, so it is [Fixed 2; Fixed 3] and `int`.

   A slice with qualifiers of its own is an element, as they come after its
   brackets. *)
let rec bracketed ({ ty; access; alignment } as slot : slot) =
  match ty with
  | Array { element; length } ->
      let brackets, element = bracketed { slot with ty = element } in
      (Fixed length :: brackets, element)
  | Slice _ when access = Qualifier.full_access && alignment = Own ->
      let brackets, element = bracketed (Core_type.slice_element ty) in
      (Unknown_length :: brackets, element)
  | Integer _ | Floating _ | Bool | Pointer _ | Void | Function_pointer _
  | Adt _ | Abstract _ | Slice _ ->
      ([], slot)

let pp_bracket ppf = function
  | Fixed length -> Format.fprintf ppf "[%d]" length
  | Unknown_length -> Format.pp_print_string ppf "[]"

let rec pp_slot naming ppf slot =
  let brackets, element = bracketed slot in
  let qualifiers = Core_type.qualifiers element in
  (match (Qualifier.place_text element.alignment qualifiers, element.ty) with
  | None, ty -> pp_element naming ppf ty
  | Some text, ((Pointer _ | Function_pointer _ | Slice _) as ty) ->
      Format.fprintf ppf "%a %s" (pp_element naming) ty text
  | ( Some text,
      ((Integer _ | Floating _ | Bool | Void | Adt _ | Abstract _ | Array _) as
       ty) ) ->
      Format.fprintf ppf "%s %a" text (pp_element naming) ty);
  List.iter (pp_bracket ppf) brackets

(* Without the qualifiers around it. *)
and pp_element naming ppf = function
  | Integer ty -> Integer.pp ppf ty
  | Floating ty -> Floating.pp ppf ty
  | Bool -> Format.pp_print_string ppf "bool"
  | Pointer _ as ty ->
      Format.fprintf ppf "%a*" (pp_slot naming) (Core_type.pointee ty)
  | Void -> Format.pp_print_string ppf "void"
  | Function_pointer signature ->
      Format.fprintf ppf "%a%a*" (pp_ty naming) signature.result
        (pp_params naming) signature
  | Adt id -> pp_adt naming ppf id
  | Abstract symbol -> pp_abstract naming ppf symbol
  | (Array _ | Slice _) as ty -> pp_ty naming ppf ty

and pp_ty naming ppf ty = pp_slot naming ppf (Core_type.unqualified ty)

and pp_params naming ppf { params; is_variadic; result = _ } =
  Format.fprintf ppf "(%a%s)"
    (pp_commas (pp_ty naming))
    (Iarray.to_list params)
    (if is_variadic then ", ..." else "")

(* Names *)

(* A variable that the compiler made has a number for a name. *)
let pp_mark ppf name =
  match name.[0] with '0' .. '9' -> Format.pp_print_char ppf '%' | _ -> ()

(* What is in a module inside the file has the name of that before it, as
   `a::checks` after `module a = cell(int_ord);`. *)
let pp_symbol_name ppf symbol =
  Symbol.Owner.path (Symbol.owner symbol)
  |> List.iter (Format.fprintf ppf "%s::");
  let name = Symbol.name symbol in
  pp_mark ppf name;
  Format.pp_print_string ppf name

let symbol_name = Format.asprintf "%a" pp_symbol_name

(* The number is that in the module, so another module can have the same one. A
   declaration of C has none, as it is known by its key. *)
let pp_numbered_symbol ppf symbol =
  match Symbol.index symbol with
  | Some index -> Format.fprintf ppf "%a#%d" pp_symbol_name symbol index
  | None -> pp_symbol_name ppf symbol

let pp_symbol naming ppf symbol =
  match naming with
  | Numbered -> pp_numbered_symbol ppf symbol
  | Repeated { globals; _ } when Names.mem (symbol_name symbol) globals ->
      Format.fprintf ppf "%s::%a"
        (Symbol.Module_id.name (Symbol.module_id symbol))
        pp_numbered_symbol symbol
  | Qualified | Repeated _ -> pp_symbol_name ppf symbol

let pp_global naming ppf = function
  | Native symbol -> pp_symbol naming ppf symbol
  | C_symbol { name; never_returns = _ } -> Format.fprintf ppf "extern::%s" name
  | Header_function name | Header_variable { name; _ } | Header_macro name ->
      Format.fprintf ppf "header::%s" name

let local_name ({ kind; _ } : local) =
  match kind with Variable name -> name | Temporary -> None

let pp_local naming ppf ({ index; _ } as local : local) =
  match local_name local with
  | None -> Format.fprintf ppf "%%%d" index
  | Some name when is_repeated name naming ->
      Format.fprintf ppf "%s%%%d" name index
  | Some name -> Format.pp_print_string ppf name

let pp_declared naming ppf (local : local) =
  Format.fprintf ppf "%a %a" (pp_slot naming) local.slot (pp_local naming) local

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

(* `c"hi"` is a pointer to the text of Clam's `"hi"`, and so `cu"hi"` is one to
   that of `u"hi"`. *)
let text_prefix : Integer.t -> string = function
  | Plain_char _ -> "c"
  | Ranked (Char, Unsigned) -> "cu8"
  | Ranked (Short, Unsigned) -> "cu"
  | Ranked (Int, Unsigned) -> "cU"
  | Ranked (Int, Signed) -> "cL"
  | Ranked ((Char | Short), Signed) | Ranked ((Long | Long_long), _) ->
      failwith "text of what is not a character"

let pp_text ppf element units =
  Format.fprintf ppf {|%s"%a"|} (text_prefix element)
    (fun ppf -> Iarray.iter (pp_unit ppf))
    units

let pp_constant naming ppf = function
  | Integer_value { value; _ } -> Z.pp_print ppf value
  | Floating_value { value; _ } -> Floating.pp_value ppf value
  | Bool_value b -> Format.pp_print_bool ppf b
  | Null _ -> Format.pp_print_string ppf "nullptr"
  | Function { global; _ } -> Format.fprintf ppf "&%a" (pp_global naming) global
  | Text { element; units } -> pp_text ppf element units
  | Zero ty -> Format.fprintf ppf "(%a){}" (pp_ty naming) ty
  | Align_of slot -> Format.fprintf ppf "alignof(%a)" (pp_slot naming) slot

(* Places *)

(** How tightly the outermost operator holds its operands, the loosest first. *)
type level = Prefix | Postfix

let pp_parenthesized pp ppf = Format.fprintf ppf "(%a)" pp

let pp_root naming ppf = function
  | Local local -> pp_local naming ppf local
  | Global { global; _ } -> pp_global naming ppf global

let pp_index naming ppf = function
  | Index_local local -> pp_local naming ppf local
  | Index_constant { value; _ } -> Z.pp_print ppf value

type written = { level : level; pp : Format.formatter -> unit }

(* What a postfix operator comes after. It needs parentheses if its own operator
   is a prefix, as `*p[0]` is `*(p[0])` and not `( *p )[0]`. *)
let pp_before_postfix ppf { level; pp } =
  match level with
  | Prefix -> pp_parenthesized (fun ppf () -> pp ppf) ppf ()
  | Postfix -> pp ppf

(* The text grows with each projection. A [Deref] with a [Member] after it is
   one arrow, so `p->next->count` is

   {v
   p                            the root
   p->next                      Deref, Member next
   p->next->count               Deref, Member count
   v} *)
let rec projected naming outer projections =
  let postfix format =
    Format.kdprintf (fun pp -> { level = Postfix; pp }) format
  in
  match projections with
  | [] -> outer
  | Deref :: Member { member; _ } :: rest ->
      projected naming
        (postfix "%a->%a" pp_before_postfix outer pp_member_name member)
        rest
  | next :: rest ->
      let written =
        match next with
        | Deref -> { level = Prefix; pp = Format.dprintf "*%t" outer.pp }
        | Member { member; _ } ->
            postfix "%a%a" pp_before_postfix outer pp_member member
        | Tag _ -> postfix "#tag(%t)" outer.pp
        | Element index | Deref_element index ->
            postfix "%a[%a]" pp_before_postfix outer (pp_index naming) index
      in
      projected naming written rest

let written_place naming { root; projections } =
  let pp ppf = pp_root naming ppf root in
  projected naming { level = Postfix; pp } projections

let pp_place naming ppf place = (written_place naming place).pp ppf

(* Values *)

(* `-1` and `&f` start with an operator. *)
let constant_level = function
  | Integer_value { value; _ } when Z.sign value < 0 -> Prefix
  | Function _ -> Prefix
  | Integer_value _ | Floating_value _ | Bool_value _ | Null _ | Text _ | Zero _
  | Align_of _ ->
      Postfix

let position_text = function
  | Index -> "#check_index"
  | Slice_end -> "#check_slice_end"
  | Slice_start -> "#check_slice_start"

let pp_operand naming ppf = function
  | Constant constant -> pp_constant naming ppf constant
  | Load place -> pp_place naming ppf place

let pp_operands naming = pp_commas (pp_operand naming)

(* An operand that a postfix operator comes after. *)
let pp_postfix_operand naming ppf operand =
  let level =
    match operand with
    | Constant constant -> constant_level constant
    | Load place -> (written_place naming place).level
  in
  pp_before_postfix ppf
    { level; pp = (fun ppf -> pp_operand naming ppf operand) }

let pp_aggregate pp_part naming ppf = function
  (* In Clam, braces with no names in them would list the elements. *)
  | Make_struct ((Slice _ as ty), [ pointer; length ]) ->
      Format.fprintf ppf "(%a){.ptr = %a, .len = %a}" (pp_ty naming) ty pp_part
        pointer pp_part length
  | Make_struct (ty, values) ->
      Format.fprintf ppf "(%a){%a}" (pp_ty naming) ty (pp_commas pp_part) values
  | Make_union { id; member; value } ->
      Format.fprintf ppf "(%a){%a = %a}" (pp_adt naming) id pp_member member
        pp_part value
  | Make_case { id; case; payload; _ } ->
      Format.fprintf ppf "(%a){%a = %a}" (pp_adt naming) id pp_member case
        pp_part payload
  | Make_array { values; _ } as array ->
      let ty = Core_type.of_aggregate array in
      Format.fprintf ppf "(%a){%a}" (pp_ty naming) ty (pp_commas pp_part)
        (Iarray.to_list values)

let rec pp_static naming ppf : static -> unit = function
  | Constant constant -> pp_constant naming ppf constant
  | Address_of { root; projections; slot = _ } ->
      let { pp; _ } =
        match root with
        | Variable { global; _ } ->
            let pp ppf = pp_global naming ppf global in
            projected naming { level = Postfix; pp } projections
        | Variable_at pointer ->
            let pp ppf = pp_static naming ppf pointer in
            projected naming { level = Prefix; pp } (Deref :: projections)
      in
      Format.fprintf ppf "&%t" pp
  | Cast (ty, value) ->
      Format.fprintf ppf "(%a)%a" (pp_ty naming) ty (pp_static naming) value
  | Aggregate aggregate -> pp_aggregate (pp_static naming) naming ppf aggregate

let pp_rvalue naming ppf =
  let pp_operand = pp_operand naming in
  let pp_infix op a b =
    Format.fprintf ppf "%a %s %a" pp_operand a op pp_operand b
  in
  function
  | Use operand -> pp_operand ppf operand
  | Address_of { place; slot = _ } ->
      Format.fprintf ppf "&%a" (pp_place naming) place
  | Aggregate aggregate -> pp_aggregate pp_operand naming ppf aggregate
  | Check_bound { kind; value; limit; _ } ->
      Format.fprintf ppf "%s(%a)" (position_text kind) (pp_operands naming)
        [ value; limit ]
  | Assert_present { pointer; _ } ->
      Format.fprintf ppf "%a!" (pp_postfix_operand naming) pointer
  | Cast (ty, operand) ->
      Format.fprintf ppf "(%a)%a" (pp_ty naming) ty pp_operand operand
  | Arith { op; lhs; rhs; _ } -> pp_infix (Operator.arith_text op) lhs rhs
  | In_range { value; range; _ } ->
      let { Integer.from; to_ } = range in
      Format.fprintf ppf "#in_range(%a, %a, %a)" pp_operand value Z.pp_print
        from Z.pp_print to_
  | Floating_to_integer { into; value; _ } ->
      Format.fprintf ppf "#truncate(%a, %a)" Integer.pp into pp_operand value
  | Bit_not (_, operand) -> Format.fprintf ppf "~%a" pp_operand operand
  | Floating_arith { op; lhs; rhs; _ } ->
      pp_infix (Floating.operator_text op) lhs rhs
  | Floating_negate (_, operand) ->
      Format.fprintf ppf "-%a" (pp_postfix_operand naming) operand
  | Compare (op, a, b) -> pp_infix (Operator.compare_text op) a b
  | Not operand -> Format.fprintf ppf "!%a" pp_operand operand

(* Statements *)

let pp_callee naming ppf = function
  | Constant (Function { global; _ }) -> pp_global naming ppf global
  | (Constant _ | Load _) as pointer -> pp_postfix_operand naming ppf pointer

let pp_result naming =
  Format.pp_print_option (fun ppf ->
      Format.fprintf ppf "%a = " (pp_declared naming))

let failure_text = function
  | No_enumerator -> "no enumerator"
  | No_case -> "no case"
  | Returned -> "returned"

let has_body ({ kind; _ } : stmt) =
  match kind with
  | If _ | Loop _ | Labeled _ | Switch _ | Block _ -> true
  | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Call _ | Break _
  | Fail _ | Return _ ->
      false

(* At most one statement, with no others in it. *)
let is_short = function
  | [] -> true
  | [ only ] -> not (has_body only)
  | _ :: _ :: _ -> false

let rec pp_stmt naming ppf ({ kind; _ } : stmt) =
  match kind with
  | Declare (local, None) -> Format.fprintf ppf "%a;" (pp_declared naming) local
  | Declare (local, Some e) ->
      Format.fprintf ppf "%a = %a;" (pp_declared naming) local
        (pp_rvalue naming) e
  | Assign (place, e) ->
      Format.fprintf ppf "%a = %a;" (pp_place naming) place (pp_rvalue naming) e
  | Read_volatile (local, place) ->
      Format.fprintf ppf "%a = read volatile %a;" (pp_declared naming) local
        (pp_place naming) place
  | Write_volatile (place, e) ->
      Format.fprintf ppf "write volatile %a = %a;" (pp_place naming) place
        (pp_operand naming) e
  | Call { result; callee; args } ->
      Format.fprintf ppf "%a%a(%a);" (pp_result naming) result
        (pp_callee naming) callee (pp_operands naming) args
  | If { condition; then_; else_ } ->
      let pp_arm =
        if is_short then_ && is_short else_ then pp_short else pp_body
      in
      Format.fprintf ppf "if (%a) %a%a" (pp_operand naming) condition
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
  | Return (Constant (Zero Void)) -> Format.pp_print_string ppf "return;"
  | Return e -> Format.fprintf ppf "return %a;" (pp_operand naming) e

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
  | [ ({ kind = If _; _ } as next) ] ->
      Format.fprintf ppf " else %a" (pp_stmt naming) next
  | body -> Format.fprintf ppf " else %a" (pp_arm naming) body

and pp_switch naming ppf value cases default =
  let pp_constant ppf = Format.fprintf ppf "case %a: " (pp_constant naming) in
  let pp_case ppf (constants, label) =
    Format.fprintf ppf "@;<0 2>%abreak %a;"
      (fun ppf -> List.iter (pp_constant ppf))
      constants pp_label label
  in
  Format.fprintf ppf "switch (%a) {%a@;<0 2>default: break %a;@,}"
    (pp_operand naming) value
    (fun ppf -> List.iter (pp_case ppf))
    cases pp_label default

(* The module *)

(* The names that are there more than once. *)
let repeated names =
  let add (seen, repeated) name =
    if Names.mem name seen then (seen, Names.add name repeated)
    else (Names.add name seen, repeated)
  in
  let _, repeated = List.fold ~init:(Names.empty, Names.empty) add names in
  repeated

(* Every local that is declared somewhere in the statements, for [repeated]. *)
let rec declared stmts = List.concat_map declared_by stmts

and declared_by ({ kind; _ } : stmt) =
  match kind with
  | Declare (local, _) | Read_volatile (local, _) -> [ local ]
  | Call { result; _ } -> Option.to_list result
  | If { then_; else_; _ } -> declared then_ @ declared else_
  | Loop { body; _ } | Labeled (_, body) | Block body -> declared body
  | Assign _ | Write_volatile _ | Break _ | Switch _ | Fail _ | Return _ -> []

let native = function
  | Native symbol -> Some symbol
  | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ -> None

(* Every function and variable is among the imports, defined here or not. *)
let global_names imports =
  imports
  |> List.filter_map (fun import -> native (Core_type.imported import))
  |> List.map symbol_name

let pp_noreturn ppf = function
  | C_symbol { never_returns = true; _ } ->
      Format.pp_print_string ppf "[[noreturn]] "
  | C_symbol { never_returns = false; _ }
  | Native _ | Header_function _ | Header_variable _ | Header_macro _ ->
      ()

let pp_import naming ppf = function
  | Import_function (global, signature) ->
      Format.fprintf ppf "import %a%a %a%a;" pp_noreturn global (pp_ty naming)
        signature.result (pp_global naming) global (pp_params naming) signature
  | Import_variable (global, slot) ->
      Format.fprintf ppf "import %a %a;" (pp_slot naming) slot
        (pp_global naming) global

let pp_variable naming ppf ({ symbol; slot; value; _ } : variable) =
  Format.fprintf ppf "%a %a = %a;" (pp_slot naming) slot (pp_symbol naming)
    symbol (pp_static naming) value

(* A local `x` gets a number if there is another one, or a global `x`. [globals]
   is made once for the module, as it can have a name for each function. *)
let pp_function module_ ~globals ppf ({ symbol; params; result; body; _ } : fn)
    =
  let names = List.filter_map local_name (params @ declared body) in
  let is_global name = Names.mem name globals in
  let locals =
    List.filter is_global names |> Names.of_list |> Names.union (repeated names)
  in
  let naming = Repeated { module_ with locals } in
  Format.fprintf ppf "%a %a(%a) %a" (pp_ty naming) result (pp_symbol naming)
    symbol
    (pp_commas (pp_declared naming))
    params (pp_body naming) body

let pp_member_decl naming ppf = function
  | Whole slot -> pp_slot naming ppf slot
  | Bits { slot; width } ->
      Format.fprintf ppf "%a : %d" (pp_slot naming) slot width
  | Padding { ty; width } ->
      Format.fprintf ppf "%a _ : %d" (pp_ty naming) ty width

let pp_adt_definition naming ppf { id; body; number = _; layout = _ } =
  let pp_members pp ppf = Iarray.iter (Format.fprintf ppf "%a; " pp) in
  match body with
  | Struct members ->
      Format.fprintf ppf "type %a = struct { %a};" (pp_adt naming) id
        (pp_members (pp_member_decl naming))
        members
  | Union members ->
      Format.fprintf ppf "type %a = union { %a};" (pp_adt naming) id
        (pp_members (pp_member_decl naming))
        members
  | Enum_union { tag; payloads } ->
      Format.fprintf ppf "type %a = enum union : %a { %a};" (pp_adt naming) id
        Integer.pp tag
        (pp_members (pp_slot naming))
        payloads

let pp_adt_declaration naming ppf ({ id; adt_kind; number = _ } : declaration) =
  let text =
    match adt_kind with
    | A_struct -> "struct"
    | A_union -> "union"
    | An_enum_union -> "enum union"
  in
  Format.fprintf ppf "type %a = %s;" (pp_adt naming) id text

(* Of the imports, only what the module does not define itself is written. *)
let pp ppf
    { adts; declared; imports; variables; functions; file = _; headers = _ } =
  let globals = global_names imports in
  let adts =
    Symbol.Body_id.Map.bindings adts |> List.map (fun (_, adt) -> adt)
  in
  let declared =
    Symbol.Body_id.Map.bindings declared
    |> List.map (fun (_, declaration) -> declaration)
  in
  let types =
    List.map (fun ({ id; _ } : declaration) -> adt_name id) declared
    @ List.map (fun ({ id; _ } : adt) -> adt_name id) adts
  in
  let module_ =
    { types = repeated types; globals = repeated globals; locals = Names.empty }
  in
  let naming = Repeated module_ in
  let global_names = Names.of_list globals in
  let defined =
    List.map (fun ({ symbol; _ } : variable) -> symbol) variables
    @ List.map (fun ({ symbol; _ } : fn) -> symbol) functions
    |> Symbol.Set.of_list
  in
  let is_from_elsewhere import =
    match Core_type.imported import with
    | Native symbol -> not (Symbol.Set.mem symbol defined)
    | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ ->
        true
  in
  let imports = List.filter is_from_elsewhere imports in
  let lines pp = function
    | [] -> []
    | items -> [ (fun ppf -> Format.pp_print_list pp ppf items) ]
  in
  let groups =
    lines (pp_adt_declaration naming) declared
    @ lines (pp_adt_definition naming) adts
    @ lines (pp_import naming) imports
    @ lines (pp_variable naming) variables
    @ List.map
        (fun f ppf -> pp_function module_ ~globals:global_names ppf f)
        functions
  in
  let pp_sep ppf () = Format.fprintf ppf "@,@," in
  Format.fprintf ppf "@[<v>%a@]"
    (Format.pp_print_list ~pp_sep (fun ppf group -> group ppf))
    groups

let pp_qualified_ty = pp_ty Qualified
let pp_ty = pp_ty Numbered
let pp_slot = pp_slot Numbered
let pp_place = pp_place Numbered
let pp_static = pp_static Numbered
let pp_operand = pp_operand Numbered
let pp_rvalue = pp_rvalue Numbered
let pp_stmt ppf = Format.fprintf ppf "@[<v>%a@]" (pp_stmt Numbered)
