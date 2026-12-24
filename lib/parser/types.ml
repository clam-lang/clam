open Machinery
open Grammar_intf
module C = Cst

module Make (E : EXPR) (D : DECL) = struct
  (* Bracket suffixes read in C order within a run, so what comes before a
     suffix matters. *)
  type previous = Bracket | Not_bracket
  type seen = No_params | Some_params

  (* Whether the first brackets of a C array declarator hold a length. *)
  type length = Sized | Unsized

  let join a b =
    match (a, b) with
    | Type_only, (Type_only | Name_like | Call_like)
    | (Name_like | Call_like), Type_only ->
        Type_only
    | Call_like, (Name_like | Call_like) | Name_like, Call_like -> Call_like
    | Name_like, Name_like -> Name_like

  (* Diagnostics *)

  let native_tag st ~keyword =
    let name = Token.spelling (nth st 0) in
    error st ~label:"a tag"
      ~notes:
        [
          Printf.sprintf "a type is named with `type`: `type %s = %s { ... };`"
            name keyword;
        ]
      (Printf.sprintf "`%s` with a body must not have a tag" keyword)

  let tag_without_module st ~keyword =
    let name = Token.spelling (nth st 0) in
    error st ~label:"a tag with no module"
      ~notes:
        [
          Printf.sprintf
            "`%s %s` can only refer to a tag from a C header: to use a type \
             named with `type`, write `%s` alone"
            keyword name name;
        ]
      (Printf.sprintf
         "a tag must be qualified by the module of its C header: `%s m::%s`"
         keyword name)

  let tag_with_body st =
    error st ~label:"a body" "a tag from a C header must not be given a body"

  (* `enum union m::name`: C has no enum unions, so no header declares one. *)
  let enum_union_tag st =
    let m = open_ st in
    let first = position st in
    path st;
    let last = position st in
    error_at st
      (span_of st { first; last })
      ~label:"a tag"
      ~notes:
        [
          Printf.sprintf
            "an enum union is named with `type`: `type %s = enum union { ... \
             };`"
            (spelled st { first = last - 1; last });
        ]
      "`enum union` must not have a tag: C has no enum unions, so no C header \
       declares one";
    finish st m C.ErrorTree

  let qualifier_in_array_run st =
    error st ~label:"after a qualifier"
      ~notes:[ "write the qualifier after the last bracket" ]
      "what a qualifier between two bracket suffixes applies to is not decided \
       yet"

  let c_function_pointer_declarator st (opening : Token.t) ~written =
    error_at st opening.span ~label:"a C declarator"
      ~notes:
        [
          (match written with
          | Some written -> Printf.sprintf "write %s" written
          | None ->
              "a pointer to a function is written as a whole type before the \
               name: for example, `int (*f)(int)` is written `int(int)* f`");
        ]
      "a declared name must not be in parentheses"

  (* `int[3] xs`, from the tokens of `int xs[3]` *)
  let respelled st ~ty ~suffix ~name =
    Printf.sprintf "`%s%s %s`" (spelled st ty) suffix
      (spelled st { first = name; last = name + 1 })

  let c_array_declarator_error st ~brackets ?notes message =
    error_at st (span_of st brackets) ~label:"a C array declarator" ?notes
      message

  let sized_array_declarator st ~brackets ~ty ~name =
    c_array_declarator_error st ~brackets
      (Printf.sprintf
         "an array's length must be written in the type, before the name: %s"
         (respelled st ~ty ~suffix:(spelled st brackets) ~name))

  let pointer_parameter_note st ~ty ~name =
    Printf.sprintf
      "%s is the pointer that C makes of a parameter declared as an array"
      (respelled st ~ty ~suffix:"*" ~name)

  (* C adjusts `int xs[3]` to a pointer, and `int[3] xs` is an array passed
     by value, so neither is said to be what was meant. *)
  let sized_array_parameter st ~brackets ~ty ~name =
    c_array_declarator_error st ~brackets
      ~notes:
        [
          Printf.sprintf "%s is an array, which is passed by value"
            (respelled st ~ty ~suffix:(spelled st brackets) ~name);
          pointer_parameter_note st ~ty ~name;
        ]
      "an array's length must be written in the type, before the name"

  let slice_note st ~ty ~name =
    Printf.sprintf "%s is a slice: a pointer and a length"
      (respelled st ~ty ~suffix:"[]" ~name)

  let array_of_initializer st ~brackets ~ty ~name =
    c_array_declarator_error st ~brackets
      (Printf.sprintf
         "an array that takes its length from its initializer must be written \
          with `[*]` in the type, before the name: %s"
         (respelled st ~ty ~suffix:"[*]" ~name))

  let array_without_length st ~brackets ~ty ~name =
    c_array_declarator_error st ~brackets
      ~notes:
        [
          Printf.sprintf
            "%s is an array that takes its length from its initializer"
            (respelled st ~ty ~suffix:"[*]" ~name);
          slice_note st ~ty ~name;
        ]
      "the brackets of an array must be written in the type, before the name"

  (* At what follows the brackets of `int a[]`. *)
  let unsized_array_variable st ~brackets ~ty ~name =
    if at st Token.Eq then array_of_initializer st ~brackets ~ty ~name
    else array_without_length st ~brackets ~ty ~name

  let unsized_array_parameter st ~brackets ~ty ~name =
    c_array_declarator_error st ~brackets
      ~notes:[ slice_note st ~ty ~name; pointer_parameter_note st ~ty ~name ]
      "the brackets of an array must be written in the type, before the name"

  let flexible_array_member st ~brackets ~ty ~name =
    error_at st (span_of st brackets) ~label:"a flexible array member"
      ~notes:
        [
          Printf.sprintf
            "%s is a slice, a pointer and a length, and not storage at the end \
             of the struct"
            (respelled st ~ty ~suffix:"[]" ~name);
        ]
      "flexible array members are not supported yet"

  let array_declarator_on_type_name st ~brackets =
    c_array_declarator_error st ~brackets
      "the brackets of an array type must be written in the type, after the `=`"

  (* `name[3]`, `name[]`: C's declarator, after the name. What to write for
     it depends on what is declared and on whether a length is given. *)
  let c_array_declarator st declaring ~name =
    let length = if nth st 1 = Token.RBracket then Unsized else Sized in
    let first = position st in
    let m = open_ st in
    while at st Token.LBracket do
      balanced st
    done;
    finish st m C.ErrorTree;
    let brackets = { first; last = position st } in
    match (declaring, length) with
    | (Variable ty | Member ty), Sized ->
        sized_array_declarator st ~brackets ~ty ~name
    | Parameter ty, Sized -> sized_array_parameter st ~brackets ~ty ~name
    | Variable ty, Unsized -> unsized_array_variable st ~brackets ~ty ~name
    | Parameter ty, Unsized -> unsized_array_parameter st ~brackets ~ty ~name
    | Member ty, Unsized -> flexible_array_member st ~brackets ~ty ~name
    | Type_name, (Sized | Unsized) -> array_declarator_on_type_name st ~brackets

  let storage_class_on_member st =
    error st ~label:"a storage class"
      (Printf.sprintf "a member must not be declared %s" (describe (nth st 0)))

  let variadic_not_last st =
    error st ~label:"after `...`" "`...` must be the last parameter"

  let variadic_alone st =
    error st ~label:"no parameter before it"
      "`...` must come after at least one parameter"

  let variadic_definition st =
    error st ~label:"not supported yet"
      ~notes:[ "a variadic function from a C header can still be called" ]
      "a function with `...` in its parameter list cannot be declared yet"

  (* `_Atomic`, `_Atomic(T)`, `_BitInt(N)` *)
  let unsupported_with_argument st =
    let m = open_ st in
    not_supported_yet st;
    advance st;
    if at st Token.LParen then balanced st;
    finish st m C.ErrorTree

  let basic_first k = basic_type_keyword k || k = Token.Bitint

  let at_qualifier st =
    match nth st 0 with
    | Token.Const | Volatile | Restrict -> true
    | Atomic -> nth st 1 <> Token.LParen
    | _ -> false

  (* What can follow a declared name. A keyword before one of these was meant
     as a name. *)
  let name_follower : Token.kind -> bool = function
    | Token.Eq | Semi | Comma | LParen | RParen | LBracket | Colon -> true
    | _ -> false

  (* A name alone with its `*` in parentheses, then parameters: the whole
     type to write is the type, the parameters and `*`. Anything else in the
     parentheses is not respelled. *)
  let function_pointer_type st declaring ~first =
    match (declaring, nth st 2, nth st 3, nth st 4) with
    | ( (Variable ty | Parameter ty | Member ty),
        Token.Ident _,
        Token.RParen,
        Token.LParen ) ->
        Some (ty, { first = first + 4; last = first + 4 })
    | (Variable _ | Parameter _ | Member _ | Type_name), _, _, _ -> None

  let function_pointer_declarator st declaring =
    let m = open_ st in
    let opening = current st in
    let first = position st in
    let simple = function_pointer_type st declaring ~first in
    balanced st;
    if at st Token.LParen then balanced st;
    let written =
      match (simple, previous st) with
      | Some (ty, params), Some Token.RParen ->
          let params = spelled st { params with last = position st } in
          Some (respelled st ~ty ~suffix:(params ^ "*") ~name:(first + 2))
      | (Some _ | None), _ -> None
    in
    c_function_pointer_declarator st opening ~written;
    finish st m C.ErrorTree

  let declared_name st declaring =
    match (nth st 0, nth st 1) with
    | Token.Ident _, _ ->
        let name = position st in
        advance st;
        if at st Token.LBracket then c_array_declarator st declaring ~name;
        Named
    | Token.LParen, Token.Star ->
        function_pointer_declarator st declaring;
        Named
    | k, follower when is_keyword k && name_follower follower ->
        skip_expected_name st "a name";
        Named
    | _ -> Unnamed

  let rec type_ st =
    nested st
      ~too_deep:(fun () ->
        ignore (skip_element st);
        Type_only)
      (fun () -> qualified_type st)

  and qualified_type st =
    let m = open_ st in
    let before = qualifiers st in
    let specifier = specifier st in
    let after = qualifiers st in
    let shape =
      suffixes st ~previous:Not_bracket (join before (join specifier after))
    in
    finish st m C.Type;
    shape

  and qualifiers st =
    if at_qualifier st then (
      commit st;
      while at_qualifier st do
        qualifier st
      done;
      Type_only)
    else Name_like

  and qualifier st =
    match nth st 0 with
    | Token.Atomic -> unsupported_with_argument st
    | _ -> advance st

  and specifier st =
    match nth st 0 with
    | Token.Ident _ -> name st
    | Struct | Union -> keyword_specifier st struct_or_union
    | Enum -> keyword_specifier st enum
    | Typeof | Typeof_unqual -> keyword_specifier st typeof
    | Atomic -> keyword_specifier st unsupported_with_argument
    | k when basic_first k -> keyword_specifier st basic
    | _ ->
        expected st "a type";
        Type_only

  (* A specifier that starts with a keyword can only be a type. *)
  and keyword_specifier st parse =
    commit st;
    parse st;
    Type_only

  (* A run of arithmetic type keywords. `_BitInt(N)` is one of them in C23. *)
  and basic st =
    let m = open_ st in
    while basic_first (nth st 0) do
      if at st Token.Bitint then unsupported_with_argument st else advance st
    done;
    finish st m C.TyBasic

  and name st =
    let m = open_ st in
    path st;
    let shape =
      if at st Token.Lt then (
        type_args st;
        Type_only)
      else Name_like
    in
    finish st m C.TyName;
    shape

  and type_args st =
    let m = open_ st in
    delimited st ~missing_comma:End_of_list ~emptiness:Not_empty ~close:Token.Gt
      ~first:(fun k -> k = Token.Auto || type_first k)
      ~what:"a type argument" type_arg;
    finish st m C.TypeArgs

  and type_arg st =
    if at st Token.Auto then ignore (leaf st C.AutoArg) else ignore (type_ st)

  and struct_or_union st =
    let m = open_ st in
    let keyword = Token.to_string (nth st 0) in
    advance st;
    tagged st m ~keyword
      ~body:(member_list ~emptiness:May_be_empty)
      ~kind:C.TyStruct

  and enum st =
    let m = open_ st in
    advance st;
    if eat st Token.Union then enum_union st m
    else
      tagged st m ~keyword:"enum" ~kind:C.TyEnum ~body:(fun st ->
          enum_base st;
          enumerator_list st)

  and enum_union st m =
    let body st =
      enum_base st;
      member_list st ~emptiness:Not_empty
    in
    if is_ident (nth st 0) && nth st 1 = Token.ColonColon then (
      enum_union_tag st;
      if at st Token.LBrace || at st Token.Colon then body st;
      finish st m C.TyEnumUnion)
    else tagged st m ~keyword:"enum union" ~kind:C.TyEnumUnion ~body

  (* After `struct`, `union`, `enum` or `enum union`: a body, or a tag from a C
     header, `m::name`. *)
  and tagged st m ~keyword ~body ~kind =
    match (nth st 0, nth st 1) with
    | Token.Ident _, Token.ColonColon -> tag st m
    | Token.Ident _, (Token.LBrace | Token.Colon) ->
        native_tag st ~keyword;
        advance st;
        body st;
        finish st m kind
    | Token.Ident _, _ ->
        tag_without_module st ~keyword;
        advance st;
        finish st m C.TyTag
    | _ ->
        body st;
        finish st m kind

  and tag st m =
    path st;
    if at st Token.LBrace then (
      let body = open_ st in
      tag_with_body st;
      balanced st;
      finish st body C.ErrorTree);
    finish st m C.TyTag

  and enum_base st = if eat st Token.Colon then ignore (type_ st)

  and member_list ~emptiness st =
    if at st Token.LBrace then (
      let m = open_ st in
      let opening = current st in
      advance st;
      (match emptiness with
      | Not_empty -> if at st Token.RBrace then expected st "a member"
      | May_be_empty -> ());
      let first = position st in
      while not (members_end st ~first) do
        if member_first st then member st
        else if Directive.at_removed st then Directive.line st (open_ st)
        else junk st "a member"
      done;
      expect_closing st Token.RBrace opening;
      finish st m C.MemberList)
    else expected_opening st Token.LBrace

  (* A keyword that starts a declaration or a statement is taken to come
     after a `}` that is missing, unless it is a storage class that by its
     layout goes with the members, the first of which is at [first]. *)
  and members_end st ~first =
    at st Token.RBrace || at_eof st
    || recovery_keyword (nth st 0)
       && (not (at st Token.Static_assert))
       && not (storage_first (nth st 0) && continues_from st first)

  and member_first st =
    match nth st 0 with
    | Token.Alignas | Static_assert -> true
    | k -> type_first k || storage_first k || Attrs.at_attributes st

  (* `static int x;` among members *)
  and storage_class st =
    let m = open_ st in
    storage_class_on_member st;
    while storage_first (nth st 0) do
      advance st
    done;
    finish st m C.ErrorTree

  and member st =
    let m = open_ st in
    if at st Token.Static_assert then D.static_assert st m
    else (
      ignore (Attrs.attributes st);
      if storage_first (nth st 0) then storage_class st;
      while at st Token.Alignas do
        alignas st
      done;
      let specifier = nth st 0 in
      let first = position st in
      ignore (type_ st);
      let ty = { first; last = position st } in
      if not (at st Token.Semi && anonymous_member st ~specifier) then
        fields st ~ty;
      expect_semi st;
      finish st m C.Member)

  (* C23's anonymous structure or union: a member whose type is a `struct` or
     `union` body and nothing else needs no name. *)
  and anonymous_member st ~specifier =
    match (specifier, previous st) with
    | (Token.Struct | Token.Union), Some Token.RBrace -> true
    | _ -> false

  and fields st ~ty =
    field st ~ty;
    while eat st Token.Comma do
      field st ~ty
    done

  (* `name`, `name : width`, or `: width` alone *)
  and field st ~ty =
    let m = open_ st in
    (match (declared_name st (Member ty), nth st 0) with
    | Named, _ | Unnamed, Token.Colon -> ()
    | Unnamed, _ -> expected_member_name st);
    if eat st Token.Colon then E.constant_expr st;
    finish st m C.Field

  and enumerator_list st =
    if at st Token.LBrace then (
      let m = open_ st in
      delimited st ~skip:skip_expected_name ~trailing_comma:Trailing_allowed
        ~emptiness:Not_empty ~close:Token.RBrace ~first:is_ident
        ~what:"an enumerator" enumerator;
      finish st m C.EnumeratorList)
    else expected_opening st Token.LBrace

  and enumerator st =
    let m = open_ st in
    advance st;
    ignore (Attrs.attributes st);
    if eat st Token.Eq then E.constant_expr st;
    finish st m C.Enumerator

  and typeof st =
    let m = open_ st in
    advance st;
    parenthesised_operand st;
    finish st m C.TyTypeof

  and alignas st =
    let m = open_ st in
    advance st;
    parenthesised_operand st;
    finish st m C.Alignas

  and parenthesised_operand st =
    if at st Token.LParen then (
      let opening = current st in
      advance st;
      ignore (type_or_expr st ~stop:(fun k -> k = Token.RParen));
      expect_closing st Token.RParen opening)
    else (
      expected_opening st Token.LParen;
      if type_first (nth st 0) then
        ignore (type_or_expr st ~stop:(fun _ -> true)))

  and suffixes st ~previous shape =
    match (nth st 0, nth st 1) with
    | Token.Star, _ ->
        ignore (leaf st C.PointerSuffix);
        suffixes st ~previous:Not_bracket Type_only
    | Token.Question, _ ->
        ignore (leaf st C.OptionalSuffix);
        suffixes st ~previous:Not_bracket Type_only
    | Token.LBracket, _ ->
        let length = array_suffix st in
        suffixes st ~previous:Bracket (join shape length)
    | Token.LParen, Token.Star -> shape
    | Token.LParen, _ ->
        let params = fn_suffix st in
        suffixes st ~previous:Not_bracket
          (join shape (join params (after_fn_suffix st)))
    | _ when at_qualifier st ->
        ignore (qualifiers st);
        qualifiers_after_suffix st ~previous;
        suffixes st ~previous:Not_bracket Type_only
    | _ -> shape

  (* `f(a)::T` can only be a member of a functor application, and nothing in
     an expression either. *)
  and after_fn_suffix st =
    if at st Token.ColonColon then (
      commit st;
      Undecided.application_in_path st;
      if at st Token.Lt then type_args st;
      Type_only)
    else Call_like

  and qualifiers_after_suffix st ~previous =
    match previous with
    | Bracket -> if at st Token.LBracket then qualifier_in_array_run st
    | Not_bracket -> ()

  (* `[]`, `[*]` or `[length]` *)
  and array_suffix st =
    let m = open_ st in
    let opening = current st in
    advance st;
    let shape =
      match (nth st 0, nth st 1) with
      | Token.RBracket, _ -> Type_only
      | Token.Star, Token.RBracket ->
          advance st;
          Type_only
      | _ ->
          memoised st Bracketed_expr (fun () -> E.expr st);
          Name_like
    in
    expect_closing st Token.RBracket opening;
    finish st m C.ArraySuffix;
    shape

  and fn_suffix st =
    let m = open_ st in
    let shape = params st ~variadic:Variadic_allowed in
    finish st m C.FnSuffix;
    shape

  and params st ~variadic =
    let opening = current st in
    advance st;
    let rec go ~seen shape =
      if at st Token.RParen || at_eof st then shape
      else if at st Token.Ellipsis then (
        variadic_param st ~variadic ~seen;
        go ~seen Type_only)
      else if type_first (nth st 0) || Attrs.at_attributes st then
        let param = param st in
        if at st Token.RParen then go ~seen:Some_params (join shape param)
        else if eat st Token.Comma then (
          element_after_comma st ~close:Token.RParen ~what:"a parameter";
          go ~seen:Some_params (join shape param))
        else after_param st ~go:(go ~seen:Some_params) (join shape param)
      else if list_recovery (nth st 0) then shape
      else (
        skip_expected st "a parameter";
        ignore (skip_to_comma st ~close:Token.RParen);
        go ~seen Type_only)
    in
    let shape = go ~seen:No_params Call_like in
    expect_closing st Token.RParen opening;
    shape

  (* A parameter that neither a comma nor the `)` follows. *)
  and after_param st ~go shape =
    expected st "`,` or `)`";
    match skip_to_comma st ~close:Token.RParen with
    | Resynced -> go shape
    | Not_resynced -> shape

  and variadic_param st ~variadic ~seen =
    (match (variadic, seen) with
    | Variadic_unsupported, (No_params | Some_params) -> variadic_definition st
    | Variadic_allowed, No_params -> variadic_alone st
    | Variadic_allowed, Some_params -> ());
    ignore (leaf st C.Variadic);
    if not (at st Token.RParen) then (
      variadic_not_last st;
      ignore (eat st Token.Comma))

  (* A parameter that is a bare type keeps the type's shape, as it could be an
     argument of a call. *)
  and param st =
    let m = open_ st in
    let attributes = Attrs.attributes st in
    let first = position st in
    let shape = type_ st in
    let named = declared_name st (Parameter { first; last = position st }) in
    finish st m C.Param;
    match (attributes, named) with
    | Attributed, (Named | Unnamed) | Bare, Named -> Type_only
    | Bare, Unnamed -> shape

  and try_type st ~stop =
    attempt st (fun () ->
        let shape = type_ st in
        if stop (nth st 0) then Some shape else None)

  (* A path, then `[e]` and `(a, b)` groups whose arguments are of the same
     form: one node that is a type or an expression. *)
  and neutral st =
    nested st
      ~too_deep:(fun () -> ignore (skip_element st))
      (fun () -> neutral_at st)

  and neutral_at st =
    let m = open_ st in
    path st;
    neutral_groups st;
    finish st m C.TypeOrExpr

  and neutral_groups st =
    match nth st 0 with
    | Token.LBracket ->
        neutral_index st;
        neutral_groups st
    | Token.LParen ->
        neutral_args st;
        neutral_groups st
    | _ -> ()

  and neutral_index st =
    let m = open_ st in
    let opening = current st in
    advance st;
    memoised st Bracketed_expr (fun () -> E.expr st);
    expect_closing st Token.RBracket opening;
    finish st m C.NeutralIndex

  and neutral_args st =
    let m = open_ st in
    delimited st ~close:Token.RParen ~first:is_ident ~what:"an argument" neutral;
    finish st m C.NeutralArgs

  and type_or_expr st ~stop =
    if type_only_first (nth st 0) then (
      ignore (type_ st);
      Type_operand)
    else if is_ident (nth st 0) then name_operand st ~stop
    else (
      E.expr st;
      Expr_operand)

  (* An operand that starts with a name: tried as a type first. *)
  and name_operand st ~stop =
    let start = checkpoint st in
    match try_type st ~stop with
    | Some Type_only -> Type_operand
    | Some (Name_like | Call_like) ->
        rollback st start;
        neutral st;
        Neutral_operand
    | None ->
        E.expr st;
        Expr_operand
end
