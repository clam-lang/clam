open Ast

let parse src =
  let { Lexer.tokens; diagnostics; comments = _ } = Lexer.run src in
  let tree, parse_diagnostics = Parser.parse_file tokens in
  diagnostics @ parse_diagnostics
  |> List.iter (fun d ->
      print_endline (Source.Diagnostic.render ~file:"t" ~src d));
  tree

let tok = function Some t -> text t | None -> "?"
let opt f = function Some x -> f x | None -> "?"
let words ts = ts |> List.map text |> String.concat " "

let form head parts =
  head :: List.filter (( <> ) "") parts
  |> String.concat " " |> Format.asprintf "(%s)"

let path_s p = Path.segments p |> List.map text |> String.concat "::"

let binary_op_s = function
  | Mul -> "*"
  | Div -> "/"
  | Rem -> "%"
  | Add -> "+"
  | Sub -> "-"
  | Shl -> "<<"
  | Shr -> ">>"
  | Lt -> "<"
  | Gt -> ">"
  | Le -> "<="
  | Ge -> ">="
  | Eq -> "=="
  | Ne -> "!="
  | Bit_and -> "&"
  | Bit_xor -> "^"
  | Bit_or -> "|"
  | Default_to -> "??"
  | And -> "&&"
  | Or -> "||"

let assign_op_s = function
  | Assign -> "="
  | Compound op -> Format.asprintf "%s=" (binary_op_s op)

let prefix_op_s = function
  | Pre_increment -> "pre++"
  | Pre_decrement -> "pre--"
  | Address_of -> "&"
  | Dereference -> "*"
  | Plus -> "+"
  | Negate -> "-"
  | Bit_not -> "~"
  | Not -> "!"

let postfix_op_s = function
  | Post_increment -> "post++"
  | Post_decrement -> "post--"
  | Assert_present -> "post!"

let attr_s a =
  let name =
    match Attr.prefix a with
    | Some p -> Format.asprintf "%s::%s" (text p) (tok (Attr.name a))
    | None -> tok (Attr.name a)
  in
  match Attr.arguments a with
  | Some args -> form name (List.map text args)
  | None -> name

let attrs_s specs =
  match List.concat_map Attr_spec.attrs specs with
  | [] -> ""
  | attrs -> form "attrs" (List.map attr_s attrs)

let rec ty_s = function
  | Ty_specifier s -> specifier_s s
  | Ty_qualified { qualifiers; ty } -> form (words qualifiers) [ ty_s ty ]
  | Ty_pointer { pointee; suffix = _ } -> form "ptr" [ ty_s pointee ]
  | Ty_optional { inner; suffix = _ } -> form "opt" [ ty_s inner ]
  | Ty_array { length; elem; suffix = _ } ->
      form "array" [ length_s length; ty_s elem ]
  | Ty_slice { elem; suffix = _ } -> form "slice" [ ty_s elem ]
  | Ty_function { suffix; result } ->
      form "fn"
        (ty_s result
        :: (List.map param_s (Fn_suffix.params suffix)
           @ [ Option.fold ~none:"" ~some:text (Fn_suffix.variadic suffix) ]))

and length_s = function Length e -> expr_s e | Length_inferred -> "*"
and type_s t = opt ty_s (Type.structure t)

and specifier_s = function
  | Spec_basic b -> (
      match Ty_basic.keywords b with
      | [ k ] -> text k
      | ks -> Format.asprintf "[%s]" (words ks))
  | Spec_name n -> (
      match Ty_name.args n with
      | [] -> opt path_s (Ty_name.path n)
      | args -> form (opt path_s (Ty_name.path n)) (List.map type_arg_s args))
  | Spec_struct s ->
      form
        (match Ty_struct.kind s with
        | Some Struct -> "struct"
        | Some Union -> "union"
        | None -> "?")
        (List.map member_s (Ty_struct.members s))
  | Spec_enum e ->
      form "enum"
        (Option.fold ~none:""
           ~some:(fun t -> form ":" [ type_s t ])
           (Ty_enum.underlying e)
        :: List.map enumerator_s (Ty_enum.enumerators e))
  | Spec_enum_union e ->
      form "enum-union"
        (Option.fold ~none:""
           ~some:(fun t -> form ":" [ type_s t ])
           (Ty_enum_union.underlying e)
        :: List.map member_s (Ty_enum_union.members e))
  | Spec_tag t ->
      form "tag"
        [
          (match Ty_tag.kind t with
          | Some Tag_struct -> "struct"
          | Some Tag_union -> "union"
          | Some Tag_enum -> "enum"
          | None -> "?");
          opt path_s (Ty_tag.path t);
        ]
  | Spec_typeof t ->
      form
        (match Ty_typeof.kind t with
        | Some Typeof -> "typeof"
        | Some Typeof_unqual -> "typeof_unqual"
        | None -> "?")
        [ opt operand_s (Ty_typeof.operand t) ]
  | Spec_error _ -> "<error>"

and type_arg_s = function Arg_type t -> type_s t | Arg_auto _ -> "auto"

and operand_s = function
  | Operand_type t -> form "type" [ type_s t ]
  | Operand_expr e -> form "expr" [ expr_s e ]
  | Operand_either e ->
      form "either"
        [
          form "type" [ opt either_type_s (Type_or_expr.as_type e) ];
          form "expr" [ opt expr_s (Type_or_expr.as_expr e) ];
        ]

and either_type_s = function
  | Either_name p -> path_s p
  | Either_array { length; elem } ->
      form "array" [ opt expr_s length; either_type_s elem ]
  | Either_function { result; params } ->
      form "fn" (either_type_s result :: List.map either_type_s params)

and alignas_s a = form "alignas" [ opt operand_s (Alignas.operand a) ]

and member_s = function
  | Member_declaration m ->
      form "member"
        ((attrs_s (Member.attributes m) :: List.map alignas_s (Member.alignas m))
        @ opt type_s (Member.ty m)
          :: List.map member_declarator_s (Member.declarators m))
  | Member_static_assert s -> static_assert_s s
  | Member_error _ -> "<error>"

and member_declarator_s f =
  match (Member_declarator.name f, Member_declarator.width f) with
  | name, Some w -> form ":" [ Option.fold ~none:"_" ~some:text name; expr_s w ]
  | name, None -> tok name

and enumerator_s e =
  match (Enumerator.value e, attrs_s (Enumerator.attributes e)) with
  | None, "" -> tok (Enumerator.name e)
  | value, attrs ->
      form
        (tok (Enumerator.name e))
        [ attrs; Option.fold ~none:"" ~some:expr_s value ]

and param_s p =
  form "param"
    [
      attrs_s (Param.attributes p);
      opt type_s (Param.ty p);
      Option.fold ~none:"" ~some:text (Param.name p);
    ]

and static_assert_s s =
  form "static_assert"
    [
      opt expr_s (Static_assert.condition s);
      Option.fold ~none:"" ~some:text (Static_assert.message s);
    ]

and expr_s = function
  | Expr_lit l -> words (Expr_lit.tokens l)
  | Expr_path p -> (
      let path = opt path_s (Expr_path.path p) in
      match Expr_path.type_args p with
      | Some args ->
          form (Format.asprintf "%s::<>" path) (List.map type_arg_s args)
      | None -> path)
  | Expr_paren p -> form "paren" [ opt expr_s (Expr_paren.inner p) ]
  | Expr_prefix p ->
      form
        (opt prefix_op_s (Expr_prefix.op p))
        [ opt expr_s (Expr_prefix.operand p) ]
  | Expr_postfix p ->
      form
        (opt postfix_op_s (Expr_postfix.op p))
        [ opt expr_s (Expr_postfix.operand p) ]
  | Expr_binary b ->
      form
        (opt binary_op_s (Expr_binary.op b))
        [ opt expr_s (Expr_binary.lhs b); opt expr_s (Expr_binary.rhs b) ]
  | Expr_cond c ->
      form "?:"
        [
          opt expr_s (Expr_cond.condition c);
          opt expr_s (Expr_cond.then_ c);
          opt expr_s (Expr_cond.else_ c);
        ]
  | Expr_call c ->
      form "call"
        (opt expr_s (Expr_call.callee c) :: List.map expr_s (Expr_call.args c))
  | Expr_index i ->
      form "index"
        [ opt expr_s (Expr_index.base i); opt expr_s (Expr_index.index i) ]
  | Expr_member f ->
      form "." [ opt expr_s (Expr_member.base f); tok (Expr_member.name f) ]
  | Expr_slice s ->
      form "slice"
        [
          opt expr_s (Expr_slice.base s);
          Option.fold ~none:"_" ~some:expr_s (Expr_slice.low s);
          Option.fold ~none:"_" ~some:expr_s (Expr_slice.high s);
        ]
  | Expr_sizeof s -> form "sizeof" [ opt operand_s (Expr_sizeof.operand s) ]
  | Expr_alignof a -> form "alignof" [ opt operand_s (Expr_alignof.operand a) ]
  | Expr_compound c ->
      form "compound"
        [
          opt operand_s (Expr_compound.ty c);
          opt (fun b -> expr_s (Expr_braced b)) (Expr_compound.initializer_ c);
        ]
  | Expr_cast c ->
      form "cast"
        [ opt operand_s (Expr_cast.ty c); opt expr_s (Expr_cast.operand c) ]
  | Expr_macro m -> macro_s m
  | Expr_braced b -> form "braced" (List.map init_item_s (Expr_braced.items b))
  | Expr_error _ -> "<error>"

and macro_s m =
  form
    (tok (Expr_macro.name m))
    (match Expr_macro.arguments m with
    | No_arguments -> []
    | String_argument s -> [ expr_s (Expr_lit s) ]
    | Arguments args -> List.map operand_s args)

and init_item_s i =
  match Init_item.designators i with
  | [] -> opt expr_s (Init_item.value i)
  | ds ->
      form "=" (List.map designator_s ds @ [ opt expr_s (Init_item.value i) ])

and designator_s d =
  match Designator.designation d with
  | Some (Designate_member name) -> Format.asprintf ".%s" (text name)
  | Some (Designate_index e) -> form "at" [ expr_s e ]
  | None -> "?"

let type_params_s = function
  | [] -> ""
  | ps -> form "type-params" (List.map (fun p -> tok (Type_param.name p)) ps)

let variable_s v =
  match Variable.initializer_ v with
  | Some e -> form (tok (Variable.name v)) [ expr_s e ]
  | None -> tok (Variable.name v)

let rec decl_s = function
  | Decl_type t ->
      form "type"
        [
          attrs_s (Type_def.attributes t);
          tok (Type_def.name t);
          type_params_s (Type_def.type_params t);
          Option.fold ~none:"abstract" ~some:type_s (Type_def.ty t);
        ]
  | Decl_var v ->
      form "var"
        (attrs_s (Var_decl.attributes v)
         :: words (Var_decl.specifiers v)
         :: words (Var_decl.qualifiers v)
         :: List.map alignas_s (Var_decl.alignas v)
        @ Option.fold ~none:"inferred" ~some:type_s (Var_decl.ty v)
          :: List.map variable_s (Var_decl.variables v))
  | Decl_fn f ->
      form "fn"
        [
          attrs_s (Fn_decl.attributes f);
          words (Fn_decl.specifiers f);
          tok (Fn_decl.name f);
          type_params_s (Fn_decl.type_params f);
          form "params"
            (List.map param_s (Fn_decl.params f)
            @ [ Option.fold ~none:"" ~some:text (Fn_decl.variadic f) ]);
          opt type_s (Fn_decl.result f);
          Option.fold ~none:"" ~some:block_s (Fn_decl.body f);
        ]
  | Decl_static_assert s -> static_assert_s s
  | Decl_macro m ->
      form "macro-declaration"
        [
          attrs_s (Macro_decl.attributes m);
          opt macro_s (Macro_decl.invocation m);
        ]
  | Decl_attr a ->
      form "attribute-declaration" [ attrs_s (Attr_decl.attributes a) ]
  | Decl_module m -> module_s m
  | Decl_module_type t ->
      form "module-type"
        [
          attrs_s (Module_type_decl.attributes t);
          tok (Module_type_decl.name t);
          opt module_type_s (Module_type_decl.module_type t);
        ]
  | Decl_using u ->
      form "using"
        [
          attrs_s (Using_decl.attributes u);
          opt using_form_s (Using_decl.form u);
        ]
  | Decl_error _ -> "<error>"

and using_form_s = function
  | Using_module path -> form "module" [ path_s path ]
  | Using_name path -> path_s path
  | Using_names { path; names } ->
      form "names" (path_s path :: List.map text names)

and module_s m =
  form "module"
    [
      attrs_s (Module_decl.attributes m);
      tok (Module_decl.name m);
      Option.fold ~none:""
        ~some:(fun a ->
          form ":" [ opt module_type_s (Module_ascription.module_type a) ])
        (Module_decl.ascription m);
      opt module_form_s (Module_decl.form m);
    ]

and module_form_s = function
  | Module_with_body body -> body_s (Module_body.decls body)
  | Functor_with_body { params; body } ->
      form "functor"
        (List.map functor_param_s params @ [ body_s (Module_body.decls body) ])
  | Functor_declared params ->
      form "functor-declared" (List.map functor_param_s params)
  | Module_bound e -> form "=" [ module_expr_s e ]

and body_s decls = form "body" (List.map decl_s decls)

and functor_param_s p =
  form "param"
    [
      tok (Functor_param.name p);
      opt module_type_s (Functor_param.module_type p);
    ]

and module_type_s = function
  | Mt_path p -> opt path_s (Mt_path.path p)
  | Mt_with w ->
      form "with"
        (opt path_s (Mt_with.path w)
        :: List.map
             (fun b ->
               form "="
                 [ tok (Type_binding.name b); opt type_s (Type_binding.ty b) ])
             (Mt_with.bindings w))
  | Mt_body b -> form "in-place" (List.map decl_s (Mt_body.decls b))
  | Mt_error _ -> "<error>"

and module_expr_s = function
  | Me_path p -> opt path_s (Me_path.path p)
  | Me_macro m -> macro_s m
  | Me_apply a ->
      form "apply"
        (opt path_s (Me_apply.functor_ a) :: List.map path_s (Me_apply.args a))
  | Me_switch s ->
      form "switch"
        (opt expr_s (Me_switch.condition s)
        :: List.map module_case_s (Me_switch.cases s))
  | Me_error _ -> "<error>"

and module_case_s c =
  form
    (match Module_case.case c with
    | Some (Case e) -> form "case" [ expr_s e ]
    | Some Default -> "default"
    | None -> "?")
    [ opt module_expr_s (Module_case.module_ c) ]

and block_s b =
  form "block" (attrs_s (Block.attributes b) :: List.map stmt_s (Block.stmts b))

(* A declaration and a block print their own attributes. *)
and stmt_s s =
  match (s, attrs_s (stmt_attributes s)) with
  | (Stmt_decl _ | Stmt_block _), _ | _, "" -> bare_stmt_s s
  | _, attrs -> form "attributed" [ attrs; bare_stmt_s s ]

and bare_stmt_s = function
  | Stmt_decl d -> decl_s d
  | Stmt_block b -> block_s b
  | Stmt_return r ->
      form "return" [ Option.fold ~none:"" ~some:expr_s (Return_stmt.value r) ]
  | Stmt_expr e -> form "expr" [ opt expr_s (Expr_stmt.expr e) ]
  | Stmt_assign a -> assign_s a
  | Stmt_empty _ -> "(empty)"
  | Stmt_if i ->
      form "if"
        [
          opt header_s (If_stmt.header i);
          opt stmt_s (If_stmt.then_ i);
          Option.fold ~none:"" ~some:stmt_s (If_stmt.else_ i);
        ]
  | Stmt_switch s ->
      form "switch"
        (opt header_s (Switch_stmt.header s)
        :: List.map clause_s (Switch_stmt.clauses s))
  | Stmt_while w ->
      form "while"
        [ opt header_s (While_stmt.header w); opt stmt_s (While_stmt.body w) ]
  | Stmt_do d ->
      form "do" [ opt stmt_s (Do_stmt.body d); opt header_s (Do_stmt.header d) ]
  | Stmt_for f ->
      form "for"
        [
          opt for_init_s (For_stmt.init f);
          Option.fold ~none:"_" ~some:expr_s (For_stmt.condition f);
          for_items_s (For_stmt.step f);
          opt stmt_s (For_stmt.body f);
        ]
  | Stmt_loop l -> form "loop" [ opt block_s (Loop_stmt.body l) ]
  | Stmt_break b ->
      form "break" [ Option.fold ~none:"" ~some:text (Break_stmt.label b) ]
  | Stmt_continue c ->
      form "continue"
        [ Option.fold ~none:"" ~some:text (Continue_stmt.label c) ]
  | Stmt_defer d -> form "defer" [ opt stmt_s (Defer_stmt.body d) ]
  | Stmt_labeled l ->
      form "label"
        [ tok (Labeled_stmt.label l); opt stmt_s (Labeled_stmt.body l) ]
  | Stmt_error _ -> "<error>"

and header_s h =
  form "header"
    [
      Option.fold ~none:"" ~some:decl_s (Cond_header.declaration h);
      Option.fold ~none:"" ~some:expr_s (Cond_header.condition h);
    ]

and clause_s c =
  form "clause"
    (List.map label_s (Case_clause.labels c)
    @ List.map stmt_s (Case_clause.body c))

and label_s l =
  let attrs = attrs_s (Case_label.attributes l) in
  match Case_label.label l with
  | Some (Label_value e) -> form "case" [ attrs; expr_s e ]
  | Some (Label_pattern p) -> form "case" [ attrs; pattern_s p ]
  | Some Label_default -> form "default" [ attrs ]
  | None -> "?"

and pattern_s p =
  let name token = Option.value (Token.name token) ~default:"?" in
  form
    ("." ^ opt name (Case_pattern.name p))
    (match Case_pattern.binding p with
    | Some (Copy token) -> [ name token ]
    | Some (Pointer_to token) -> [ form "*" [ name token ] ]
    | None -> [])

and assign_s a =
  form
    (opt assign_op_s (Assign_stmt.op a))
    [ opt expr_s (Assign_stmt.target a); opt expr_s (Assign_stmt.value a) ]

and for_init_s = function
  | For_declaration d -> decl_s d
  | For_items items -> for_items_s items
  | For_nothing -> "_"

and for_items_s = function
  | [] -> "_"
  | [ item ] -> for_item_s item
  | items -> form "list" (List.map for_item_s items)

and for_item_s = function
  | Item_expr e -> expr_s e
  | Item_assign a -> assign_s a

let show src =
  match file (Cst.Node.root (parse src)) with
  | Some f -> File.decls f |> List.iter (fun d -> print_endline (decl_s d))
  | None -> print_endline "not a file"
