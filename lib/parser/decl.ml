open Machinery
open Grammar_intf
module C = Cst

module Make (T : TYPES) (E : EXPR) (S : STMT) (M : MODULES) = struct
  (* Where a declaration is: one in the parentheses of `if` or `switch` can
     end at the `)` instead of a `;`. *)
  type place = Item | In_header

  (* How a declaration ended: `int x;`, `int f() { }`, or the `int n = f()` of
     `if (int n = f())`, before the `)`. *)
  type ended = With_semi | With_body | At_paren
  type initialized = Initialized | Uninitialized

  (* Whether a typedef is a type and then a name, with nothing around the
     name. *)
  type c_form = Plain_form | Declarator_form

  (* What was before something that is no declaration. After a stray token that
     was reported, more of them are the same mistake. *)
  type before = After_declaration | After_stray

  let declaration_only_first : Token.kind -> bool = function
    | Token.Alignas | Type | Static_assert | Module | Using | Typedef -> true
    | k -> type_only_first k || storage_first k

  let declaration_first st =
    match nth st 0 with
    | Token.Ident _ | Macro_name _ -> true
    | k -> declaration_only_first k || Attrs.at_attributes st

  let expected_function_end st = expected st "`;` or a function body"

  let function_in_block st =
    error st ~label:"not at module level"
      ~notes:
        [
          Note
            "a name declared at module level can be used before its \
             declaration, so a function needs none ahead of its use";
        ]
      "cannot declare a function inside a function"

  let c_pointer_declarator st =
    c_declarator st (current st).span ~label:"`*` on one name"
      ~notes:
        [
          Help
            "write `*` in the type, which every name in the declaration has: \
             `int* a, b;` declares two pointers";
        ]

  (* After `int (x)` the type is the function type `int(x)`, and no name
     follows. The other variables of a list follow a comma. *)
  let missing_variable_name st kind =
    match (kind, previous st) with
    | Function_type, Some Token.RParen ->
        expected st "a variable name"
          ~notes:
            [
              Note "what comes before this is a function type";
              Help "if the parentheses hold the name, remove them";
            ]
    | (Function_type | Rejected_tag | Other_type), _ ->
        expected_name st "a variable name"

  (* `enum { SIZE = 16 };`, as C has it for a constant. *)
  let enum_alone st span =
    error_at st span ~label:"declares nothing"
      ~notes:
        [
          Help "for a constant, write `constexpr int SIZE = 16;`";
          Help "for a type, write `type Size = enum { SMALL, LARGE };`";
        ]
      "`enum` without the name of a type or a variable"

  let condition_without_initializer st =
    error st ~label:"missing an initializer"
      ~notes:
        [
          Note
            "`if (int n = f())` tests `n`, and `if (int n = f(); n > 0)` tests \
             what follows the `;`";
        ]
      "declaration in a condition without an initializer"

  let conditional_as_declaration st ~ty ~place =
    expected st
      (match place with Item -> "`;`" | In_header -> "`)`")
      ~notes:
        [
          Note
            (Format.asprintf
               "this is read as a declaration of `%a` with type `%a`"
               Token.pp_spelling (kind_at st ty.last) (pp_spelled st) ty);
          Note "a conditional expression cannot have an assignment in it";
        ]

  let typedef_removed st span ~replacement =
    error_at st span ~label:"not part of the language"
      ~notes:
        [
          (match replacement with
          | Some written -> Help (Format.asprintf "write `%s`" written)
          | None ->
              Help
                "use `type`, with the name first and the whole type after the \
                 `=`: for example, `type Handler = void(int)*;`");
        ]
      "`typedef` is not supported"

  let c_header_name st =
    error st ~label:"C header name"
      ~notes:
        [
          Help
            "include a header as a module: `module stdio = #include \
             \"<stdio.h>\";`";
        ]
      "expected a string literal, found a C header name"

  let asserted st =
    E.constant_expr st;
    if eat st Token.Comma then
      if is_string (nth st 0) then advance st
      else expected st "a string literal"

  let static_assert st m =
    advance st;
    if at st Token.LParen then bracketed st asserted
    else expected_opening st Token.LParen;
    expect_semi st;
    finish st m C.StaticAssert

  (* `#include <stdio.h>`: C's header name, skipped to the end of its line or
     to a `;`. *)
  let reject_c_header_name st =
    let m = open_ st in
    c_header_name st;
    skip_line st ~stop:(fun k -> k = Token.Semi);
    finish st m C.ErrorTree

  let macro_declaration_end st =
    expect_semi st ~rule:"expected `;` after a macro used as a declaration"

  (* `#name(args);`. What it expands to is the macro's business. *)
  let macro_decl st m =
    E.macro_invocation st;
    if at st Token.Lt then (
      reject_c_header_name st;
      ignore (eat st Token.Semi);
      finish st m C.ErrorTree)
    else (
      macro_declaration_end st;
      finish st m C.MacroDecl)

  (* A token of a type that C and this language write the same way. *)
  let plain_type_token : Token.kind -> bool = function
    | Token.Ident _ | ColonColon | Star | Const | Volatile | Restrict -> true
    | k -> basic_type_keyword k

  (* Up to the `;`. The form is [Plain_form] if there were only
     [plain_type_token]s on the way: for `typedef unsigned long word;`, and not
     for `typedef int f(int);`. *)
  let rec skip_typedef st form =
    match nth st 0 with
    | Token.Semi | RBrace | Eof -> form
    | LParen | LBracket | LBrace ->
        balanced st;
        skip_typedef st Declarator_form
    | k when plain_type_token k ->
        advance st;
        skip_typedef st form
    | _ ->
        advance st;
        skip_typedef st Declarator_form

  (* `typedef unsigned long word;` is `type word = unsigned long;`. Nothing is
     suggested for one that runs over a line, which may have lost its `;`. *)
  let typedef_replacement st form ~(keyword : Token.t) { first; last } =
    match (form, previous st) with
    | Plain_form, Some (Token.Ident _)
      when last - first >= 2 && (current st).line = keyword.line ->
        Some
          (Format.asprintf "type %a = %a;" (pp_spelled st)
             { first = last - 1; last }
             (pp_spelled st)
             { first; last = last - 1 })
    | (Plain_form | Declarator_form), _ -> None

  let typedef st m =
    let keyword = current st in
    advance st;
    let first = position st in
    let form = skip_typedef st Plain_form in
    let replacement =
      typedef_replacement st form ~keyword { first; last = position st }
    in
    typedef_removed st keyword.span ~replacement;
    ignore (eat st Token.Semi);
    finish st m C.ErrorTree

  let type_params st =
    let m = open_ st in
    delimited st ~skip:skip_expected_name ~missing_comma:End_of_list
      ~emptiness:Not_empty ~close:Token.Gt ~first:is_ident
      ~what:"a type parameter" (fun st -> ignore (leaf st C.TypeParam));
    finish st m C.TypeParams

  let type_def st m =
    advance st;
    (match T.declared_name st Type_name with
    | Named -> ()
    | Unnamed -> expected_name st "a type name");
    if at st Token.Lt then type_params st;
    if eat st Token.Eq then T.type_in_definition st
    else if type_first (nth st 0) then (
      expected_eq st;
      T.type_in_definition st);
    expect_semi st;
    finish st m C.TypeDef

  (* `static`, `alignas(8)` and the like, in any order. *)
  let rec specifiers st =
    match nth st 0 with
    | Token.Alignas ->
        T.alignas st;
        specifiers st
    | k when storage_first k ->
        advance st;
        specifiers st
    | _ -> ()

  let initializer_ st =
    if eat st Token.Eq then (
      E.expr st;
      Initialized)
    else Uninitialized

  (* One name of `int a = 1, b;`, with its initializer. C's `int *a, *b` has a
     `*` on each name, which is reported at the second: the first is in the
     type. *)
  let variable st ~ty ~kind =
    let m = open_ st in
    if at st Token.Star then (
      let stars = open_ st in
      c_pointer_declarator st;
      while at st Token.Star do
        advance st
      done;
      finish st stars C.ErrorTree);
    let initialized =
      match T.declared_name st (Variable ty) with
      | Named -> initializer_ st
      | Unnamed ->
          missing_variable_name st kind;
          Uninitialized
    in
    finish st m C.Variable;
    initialized

  let more_variables st ~ty ~kind =
    while eat st Token.Comma do
      ignore (variable st ~ty ~kind)
    done;
    expect_semi st;
    With_semi

  (* `if (T x = e)`: one variable, which is the condition. *)
  let condition_variable st initialized =
    (match initialized with
    | Initialized -> ()
    | Uninitialized -> condition_without_initializer st);
    At_paren

  (* `a ? b = c : d` begins as a declaration of `b` with the type `a?`,
     and its `:` is where that goes wrong. *)
  let conditional_meant st ~ty =
    at st Token.Colon && ty.last > ty.first
    && is_ident (kind_at st ty.first)
    && kind_at st (ty.last - 1) = Token.Question

  let after_first_variable st ~ty ~level ~place =
    match level with
    | Block_level ->
        if conditional_meant st ~ty then
          conditional_as_declaration st ~ty ~place
    | File_level -> ()

  let variables st m ~ty ~kind ~level ~place =
    let first = variable st ~ty ~kind in
    after_first_variable st ~ty ~level ~place;
    let ended =
      match (place, nth st 0) with
      | Item, _ | In_header, (Token.Semi | Token.Comma) ->
          more_variables st ~ty ~kind
      | In_header, _ -> condition_variable st first
    in
    finish st m C.VarDecl;
    ended

  let function_header st =
    advance st;
    if at st Token.Lt then type_params st;
    if at st Token.LParen then (
      let m = open_ st in
      T.params st ~variadic:Variadic_unsupported;
      finish st m C.ParamList)
    else expected_opening st Token.LParen

  (* After a function header with no `;` and no `{`: whether the body
     follows with its `{` left out. A statement keyword says so, and so does
     a line that is indented further than the function. *)
  let body_follows st ~first =
    S.statement_only_first (nth st 0) || indented_past st first

  let function_body st =
    S.block st;
    With_body

  let function_end st m ~level ~first =
    let ended =
      match (nth st 0, level) with
      | Token.Semi, (File_level | Block_level) ->
          advance st;
          With_semi
      | Token.LBrace, (File_level | Block_level) -> function_body st
      | _, File_level when body_follows st ~first ->
          expected_function_end st;
          S.unbraced_block st;
          With_body
      | _, (File_level | Block_level) ->
          expected_function_end st;
          expect_semi st;
          With_semi
    in
    finish st m C.FnDecl;
    ended

  (* After the type: `name(` or `name<` starts a function, and anything else
     is a list of variables. *)
  let after_type st m ~ty ~kind ~level ~place =
    match (nth st 0, nth st 1) with
    | Token.Ident _, (Token.LParen | Token.Lt) ->
        (match level with
        | Block_level -> function_in_block st
        | File_level -> ());
        function_header st;
        function_end st m ~level ~first:ty.first
    | _ -> variables st m ~ty ~kind ~level ~place

  (* C23's `const auto x = e;` has no type, so its qualifiers belong to the
     declaration. *)
  let rec auto_type st =
    specifiers st;
    if Option.is_some (T.qualifiers st) then auto_type st

  (* A declaration that has a type, or `auto` for it: variables or a function.
     It is `static int` and then what [after_type] reads. *)
  let typed_declaration st m ~level ~place =
    let infers_type = Lookahead.infers_type st (position st) in
    specifiers st;
    let first = position st and enum = (current st).span in
    let is_enum = at st Token.Enum && nth st 1 <> Token.Union in
    let kind =
      if infers_type then (
        auto_type st;
        Other_type)
      else T.type_kind st
    in
    match (kind, nth st 0) with
    | Rejected_tag, Token.Semi ->
        advance st;
        finish st m C.VarDecl;
        With_semi
    | Other_type, Token.Semi when is_enum && previous st = Some Token.RBrace ->
        enum_alone st enum;
        advance st;
        finish st m C.VarDecl;
        With_semi
    | (Rejected_tag | Function_type | Other_type), _ ->
        after_type st m ~ty:{ first; last = position st } ~kind ~level ~place

  let declaration_after_attributes st m ~attributes ~level =
    match (nth st 0, attributes) with
    | Token.Semi, Attributed ->
        advance st;
        finish st m C.AttrDecl
    | Token.Type, (Attributed | Bare) -> type_def st m
    | Token.Typedef, (Attributed | Bare) -> typedef st m
    | Token.Static_assert, (Attributed | Bare) -> static_assert st m
    | Token.Module, (Attributed | Bare) -> M.module_declaration st m ~level
    | Token.Using, (Attributed | Bare) -> M.using_declaration st m ~level
    | Token.Macro_name _, (Attributed | Bare) when Directive.at_removed st ->
        Directive.skip_directive st m
    | Token.Macro_name _, (Attributed | Bare) -> macro_decl st m
    | _, (Attributed | Bare) ->
        ignore (typed_declaration st m ~level ~place:Item)

  let declaration st ~level =
    nested st ~too_deep:(fun () -> skip_unreported st) @@ fun () ->
    let m = open_ st in
    let attributes = Attrs.attributes st in
    declaration_after_attributes st m ~attributes ~level

  (* What cannot start a declaration is reported once, however much of it
     there is before the next declaration. *)
  let statement_among_declarations st =
    expected st "a declaration"
      ~notes:[ Note "statements can only be inside a function" ]

  (* Statements here are most likely the rest of a function that lost its
     header or its `{`, so they are read as the items of a block. *)
  let statements st ~margin = function
    | After_declaration ->
        let m = open_ st in
        statement_among_declarations st;
        S.lost_statements st ~margin;
        finish st m C.ErrorTree
    | After_stray ->
        let m = open_ st in
        S.lost_statements st ~margin;
        finish st m C.ErrorTree

  (* What is read in place of a declaration: a statement as the rest of a
     function, and anything else as junk. *)
  let not_a_declaration st ~margin before =
    match (before, nth st 0) with
    | (After_declaration | After_stray), k
      when S.statement_only_first k || k = Token.LBrace ->
        statements st ~margin before
    | After_declaration, _ -> skip_unexpected st "a declaration"
    | After_stray, _ -> skip_unreported st

  (* [margin] is the column where the first declaration starts, which shows
     whether a later line is inside something. *)
  let declaration_list st =
    let margin = (current st).col in
    let rec go before =
      if at st Token.RBrace || at_eof st then ()
      else if declaration_first st then (
        declaration st ~level:File_level;
        go After_declaration)
      else (
        not_a_declaration st ~margin before;
        go After_stray)
    in
    go After_declaration

  (* A function with a body in a header has been reported, and the condition
     is read after it as after a declaration. *)
  let header_of_ended = function
    | With_semi | With_body -> Header_declaration_then_condition
    | At_paren -> Header_declaration_alone

  let begins_declaration st ~keyword =
    match nth st 0 with
    | Token.Ident _ -> Lookahead.begins_declaration st (position st)
    | k -> keyword k || Attrs.at_attributes st

  let at_declaration st = begins_declaration st ~keyword:declaration_only_first
  let typed_first k = type_only_first k || storage_first k || k = Token.Alignas

  let header_typed st =
    let m = open_ st in
    ignore (Attrs.attributes st);
    header_of_ended (typed_declaration st m ~level:Block_level ~place:In_header)

  (* The same rule as for a block item, in the parentheses of `if`, `switch`
     and `while`. *)
  let header_declaration st =
    if begins_declaration st ~keyword:typed_first then header_typed st
    else Header_no_declaration
end
