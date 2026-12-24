open Machinery
open Grammar_intf
module C = Cst

module Make (T : TYPES) (E : EXPR) (S : STMT) (M : MODULES) = struct
  (* Whether `auto` is among a declaration's specifiers. *)
  type auto = Auto_seen | No_auto
  type start = C_tag_definition | Other_start

  (* What an attempt at a block-level declaration found. *)
  type tried = Variables of range | Function of { first : int }

  (* Where a declaration is: one in the parentheses of `if` or `switch` can
     end at the `)` instead of a `;`. *)
  type place = Item | In_header
  type ended = With_semi | At_paren
  type initialized = Initialized | Uninitialized

  (* Whether a typedef is a type and then a name, with nothing around the
     name. *)
  type c_form = Plain_form | Declarator_form

  (* What came before in a list of declarations. *)
  type before = After_declaration | After_stray

  let storage_first : Token.kind -> bool = function
    | Token.Static | Extern | Constexpr | Auto | Thread_local | Register
    | Inline | Noreturn ->
        true
    | _ -> false

  let declaration_only_first : Token.kind -> bool = function
    | Token.Alignas | Type | Static_assert | Module | Typedef -> true
    | k -> type_only_first k || storage_first k

  let declaration_first st =
    match nth st 0 with
    | Token.Ident _ | Macro_name _ -> true
    | k -> declaration_only_first k || Attrs.at_attributes st

  (* Diagnostics *)

  let nested_function st =
    error st ~label:"a function body"
      "a function must not be defined inside a function"

  let c_pointer_declarator st =
    error st ~label:"a C declarator"
      ~notes:[ "`int* a, b;` declares two pointers" ]
      "`*` must be written in the type: every name in a declaration has the \
       type written before the first"

  (* After `int (x)` the type is the function type `int(x)`, and no name
     follows. *)
  let missing_variable_name st =
    match previous st with
    | Some Token.RParen ->
        expected st "a variable name"
          ~notes:
            [
              "a declared name must not be in parentheses: what comes before \
               this is a function type";
            ]
    | Some _ | None -> expected_name st "a variable name"

  let condition_without_initializer st =
    error st ~label:"no initializer"
      ~notes:
        [
          "`if (int n = f())` tests `n`, and `if (int n = f(); n > 0)` tests \
           what follows the `;`";
        ]
      "a declaration that is a condition must have an initializer"

  let typedef_removed st span ~replacement =
    error_at st span ~label:"not part of the language"
      ~notes:
        [
          (match replacement with
          | Some written -> Printf.sprintf "write `%s`" written
          | None ->
              "the name comes first and the whole type after the `=`: `type \
               Handler = void(int)*;`");
        ]
      "there is no `typedef`: a type must be named with `type`"

  let c_header_name st =
    error st ~label:"a C header name"
      ~notes:
        [
          "a header is included as a module: `module stdio = #include \
           \"<stdio.h>\";`";
        ]
      "a file must be named by a string literal"

  let static_assert st m =
    advance st;
    if at st Token.LParen then (
      let opening = current st in
      advance st;
      E.constant_expr st;
      if eat st Token.Comma then
        if is_string (nth st 0) then advance st
        else expected st "a string literal";
      expect_closing st Token.RParen opening)
    else expected st "`(`";
    expect_semi st;
    finish st m C.StaticAssert

  (* `#include <stdio.h>`: C's header name, skipped to the end of its line or
     to a `;`. *)
  let header_name st =
    let m = open_ st in
    c_header_name st;
    skip_line st ~stop:(fun k -> k = Token.Semi);
    finish st m C.ErrorTree

  let macro_declaration_end st =
    expect_semi st
      ~rule:"a macro invocation used as a declaration must end with `;`"

  (* `#name(args);`. What it expands to is the macro's business. *)
  let macro_decl st m =
    E.macro_invocation st;
    if at st Token.Lt then (
      header_name st;
      ignore (eat st Token.Semi))
    else macro_declaration_end st;
    finish st m C.MacroDecl

  (* A token of a type that C and this language write the same way. *)
  let plain_type_token : Token.kind -> bool = function
    | Token.Ident _ | ColonColon | Star | Const | Volatile | Restrict -> true
    | k -> basic_type_keyword k

  (* Skip to the `;` that ends a typedef. *)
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
          (Printf.sprintf "type %s = %s;"
             (spelled st { first = last - 1; last })
             (spelled st { first; last = last - 1 }))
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
    let name = position st in
    (match T.declared_name st ~ty:{ first = name; last = name } with
    | Named -> ()
    | Unnamed -> expected_name st "a type name");
    if at st Token.Lt then type_params st;
    if eat st Token.Eq then ignore (T.type_ st)
    else if type_first (nth st 0) then (
      expected st "`=`";
      ignore (T.type_ st));
    expect_semi st;
    finish st m C.TypeDef

  let specifiers st =
    let rec go auto =
      match nth st 0 with
      | Token.Auto ->
          advance st;
          go Auto_seen
      | Token.Alignas ->
          T.alignas st;
          go auto
      | k when storage_first k ->
          advance st;
          go auto
      | _ -> auto
    in
    go No_auto

  let initializer_ st =
    if eat st Token.Eq then (
      E.expr st;
      Initialized)
    else Uninitialized

  let variable st ~ty =
    let m = open_ st in
    if at st Token.Star then (
      let stars = open_ st in
      c_pointer_declarator st;
      while at st Token.Star do
        advance st
      done;
      finish st stars C.ErrorTree);
    let initialized =
      match T.declared_name st ~ty with
      | Named -> initializer_ st
      | Unnamed ->
          missing_variable_name st;
          Uninitialized
    in
    finish st m C.Variable;
    initialized

  let more_variables st ~ty =
    while eat st Token.Comma do
      ignore (variable st ~ty)
    done;
    expect_semi st;
    With_semi

  (* `if (T x = e)`: one variable, which is the condition. *)
  let condition_variable st initialized =
    (match initialized with
    | Initialized -> ()
    | Uninitialized -> condition_without_initializer st);
    At_paren

  let variables st m ~ty ~place =
    let first = variable st ~ty in
    let ended =
      match (place, nth st 0) with
      | Item, _ | In_header, (Token.Semi | Token.Comma) -> more_variables st ~ty
      | In_header, _ -> condition_variable st first
    in
    finish st m C.VarDecl;
    ended

  (* `name<T>(params)`, at the name *)
  let function_header st =
    advance st;
    if at st Token.Lt then type_params st;
    if at st Token.LParen then (
      let m = open_ st in
      ignore (T.params st ~variadic:Variadic_unsupported);
      finish st m C.ParamList)
    else expected st "`(`"

  (* After a function header with no `;` and no `{`: whether the body
     follows with its `{` left out. A statement keyword says so, and so does
     a line that is indented further than the function. *)
  let body_follows st ~first =
    S.statement_only_first (nth st 0) || indented_past st first

  let function_end st m ~level ~first =
    (match (nth st 0, level) with
    | Token.Semi, (File_level | Block_level) -> advance st
    | Token.LBrace, File_level -> S.block st
    | Token.LBrace, Block_level ->
        nested_function st;
        S.block st
    | _, File_level when body_follows st ~first ->
        expected st "`;` or a function body";
        S.unbraced_block st
    | _, (File_level | Block_level) ->
        expected st "`;` or a function body";
        expect_semi st);
    finish st m C.FnDecl;
    With_semi

  (* After the type: `name(` or `name<` starts a function, and anything else
     is a list of variables. *)
  let after_type st m ~ty ~level ~place =
    match (nth st 0, nth st 1) with
    | Token.Ident _, (Token.LParen | Token.Lt) ->
        function_header st;
        function_end st m ~level ~first:ty.first
    | _ -> variables st m ~ty ~place

  (* `struct name {`, `enum name :`: C's way to declare a tag, which the type
     parser reports. *)
  let at_c_tag_definition st =
    match (nth st 0, nth st 1, nth st 2) with
    | ( (Token.Struct | Token.Union | Token.Enum),
        Token.Ident _,
        (Token.LBrace | Token.Colon) ) ->
        C_tag_definition
    | _ -> Other_start

  (* C23's `auto x = e;` has no type. A C tag definition needs no name after
     it, as it has been reported. *)
  let typed_declaration st m ~level ~place =
    let auto = specifiers st in
    let start = at_c_tag_definition st in
    let first = position st in
    (match (auto, nth st 0, nth st 1) with
    | Auto_seen, Token.Ident _, (Token.Eq | Token.Semi | Token.Comma) -> ()
    | (Auto_seen | No_auto), _, _ -> ignore (T.type_ st));
    match (start, nth st 0) with
    | C_tag_definition, Token.Semi ->
        advance st;
        finish st m C.VarDecl;
        With_semi
    | (C_tag_definition | Other_start), _ ->
        after_type st m ~ty:{ first; last = position st } ~level ~place

  let declaration_after_attributes st m ~attributes ~level =
    match (nth st 0, attributes) with
    | Token.Semi, Attributed ->
        advance st;
        finish st m C.AttrDecl
    | Token.Type, (Attributed | Bare) -> type_def st m
    | Token.Typedef, (Attributed | Bare) -> typedef st m
    | Token.Static_assert, (Attributed | Bare) -> static_assert st m
    | Token.Module, (Attributed | Bare) -> M.module_declaration st m ~level
    | Token.Macro_name _, (Attributed | Bare) when Directive.at_removed st ->
        Directive.line st m
    | Token.Macro_name _, (Attributed | Bare) -> macro_decl st m
    | _, (Attributed | Bare) ->
        ignore (typed_declaration st m ~level ~place:Item)

  let declaration st ~level =
    nested st
      ~too_deep:(fun () -> stray st)
      (fun () ->
        let m = open_ st in
        let attributes = Attrs.attributes st in
        declaration_after_attributes st m ~attributes ~level)

  (* What cannot start a declaration is reported once, however much of it
     there is before the next declaration. *)
  let statement_among_declarations st =
    expected st "a declaration"
      ~notes:[ "a statement must be inside a function" ]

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

  let not_a_declaration st ~margin before =
    match (before, nth st 0) with
    | (After_declaration | After_stray), k
      when S.statement_only_first k || k = Token.LBrace ->
        statements st ~margin before
    | After_declaration, _ -> junk st "a declaration"
    | After_stray, _ -> stray st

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

  (* `T xs[3]`: two names in a row are no expression, so this is a
     declaration with a C array declarator, which is reported. After `T * xs`
     it could be an expression. *)
  let is_ident_before st =
    match previous st with Some k -> is_ident k | None -> false

  (* A block item that starts with a name is a declaration if it can be read
     as one: a whole type, then a name, then `=`, `;` or `,`, or a function
     header and `;` or a body. Nothing before that point says which it is. *)
  let rec attempt_declaration st =
    let first = position st in
    attempt st (fun () ->
        let shape = T.type_ st in
        match (nth st 0, nth st 1) with
        | Token.Ident _, (Token.Eq | Token.Semi | Token.Comma) ->
            Some (Variables { first; last = position st })
        | (Token.Eq | Token.Semi | Token.Comma), _ when only_a_type shape ->
            Some (Variables { first; last = position st })
        | Token.Ident _, Token.LBracket when is_ident_before st ->
            Some (Variables { first; last = position st })
        | Token.Ident _, (Token.LParen | Token.Lt) -> (
            function_header st;
            match nth st 0 with
            | Token.Semi | Token.LBrace -> Some (Function { first })
            | _ -> None)
        | _ -> None)

  (* `Vec<T>[] = e;`: what cannot go on as an expression, so a declaration
     with its name left out. *)
  and only_a_type = function
    | Type_only -> true
    | Name_like | Call_like -> false

  let tried_declaration st m ~place = function
    | Variables ty -> variables st m ~ty ~place
    | Function { first } -> function_end st m ~level:Block_level ~first

  let try_declaration st m =
    match attempt_declaration st with
    | Some tried ->
        ignore (tried_declaration st m ~place:Item tried);
        Declaration
    | None -> Not_declaration

  let header_of_ended = function
    | With_semi -> Header_declaration_then_condition
    | At_paren -> Header_declaration_alone

  let typed_first k = type_only_first k || storage_first k || k = Token.Alignas

  (* The same rule as for a block item, in the parentheses of `if` and
     `switch`, except that what starts with a name and reads as a function
     declaration is left to be an expression: `if (x g();` has lost its `)`.
     Nothing is left behind when no declaration starts here. *)
  let header_declaration st =
    let start = checkpoint st in
    let m = open_ st in
    let attributes = Attrs.attributes st in
    let name_first () =
      match attempt_declaration st with
      | Some (Variables ty) ->
          header_of_ended (variables st m ~ty ~place:In_header)
      | Some (Function _) | None ->
          rollback st start;
          Header_no_declaration
    in
    match (nth st 0, attributes) with
    | Token.Ident _, (Attributed | Bare) -> name_first ()
    | k, (Attributed | Bare) when typed_first k ->
        header_of_ended
          (typed_declaration st m ~level:Block_level ~place:In_header)
    | _, (Attributed | Bare) ->
        rollback st start;
        Header_no_declaration
end
