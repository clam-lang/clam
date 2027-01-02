open Machinery
open Grammar_intf
module C = Cst

module Make (E : EXPR) (D : DECL) = struct
  (* The suffix before the one that is read. Bracket suffixes read in C order
     within a run, so a qualifier between two of them, `int[3] const [4]`, is
     reported. And a type that ends in parameters is a function. *)
  type previous = Bracket | Parameters | Neither
  type seen = No_params | Some_params
  type length = Sized | Unsized
  type closed = Closed | Unclosed
  type tag = Rejected | Accepted
  type suffixes = { qualifier : Token.t option; last : previous }

  (* [qualifier] is one of the type itself: the `const` of `int* const`, and not
     that of `const int*`. *)
  type read = { qualifier : Token.t option; kind : type_kind }

  let native_tag st ~keyword =
    let name = nth st 0 in
    error st ~label:"unexpected tag"
      ~notes:
        [
          Help
            (Format.asprintf
               "name the type with `type`: `type %a = %s { ... };`"
               Token.pp_spelling name keyword);
        ]
      (Format.asprintf "`%s` with a body cannot have a tag" keyword)

  let tag_without_module st ~keyword =
    let name = nth st 0 in
    error st ~label:"missing a module"
      ~notes:
        [
          Note "only a C header can declare a tag";
          Help
            (Format.asprintf
               "write `%s m::%a` for a tag from the header `m`, or `%a` alone \
                for a type named with `type`"
               keyword Token.pp_spelling name Token.pp_spelling name);
        ]
      "tag without the module of its C header"

  let tag_with_body st =
    error st ~label:"unexpected body" "a tag from a C header cannot have a body"

  (* `enum union m::name`: C has no enum unions, so no header declares one. *)
  let enum_union_tag st =
    let m = open_ st in
    let first = position st in
    path st;
    let last = position st in
    error_at st
      (span_of st { first; last })
      ~label:"unexpected tag"
      ~notes:
        [
          Note "C has no enum unions, so no C header declares one";
          Help
            (Format.asprintf
               "name the type with `type`: `type %a = enum union { ... };`"
               (pp_spelled st)
               { first = last - 1; last });
        ]
      "`enum union` cannot have a tag";
    finish st m C.ErrorTree

  let optional_twice st =
    error st ~label:"second `?`" "a type cannot be optional twice"

  let qualified_definition st ({ kind; span; _ } : Token.t) =
    error_at st span ~label:"qualifies the type itself"
      ~notes:
        [
          Help
            (Format.asprintf "write `%a` where the type is used instead"
               Token.pp_kind kind);
        ]
      (Format.asprintf "a type definition cannot be `%a`" Token.pp_kind kind)

  let qualifier_in_array_run st =
    error st ~label:"brackets after a qualifier"
      ~notes:
        [
          Source.Diagnostic.undecided;
          Help "write the qualifier after the last bracket";
        ]
      "a qualifier between two bracket suffixes is not supported"

  let c_function_pointer_declarator st (opening : Token.t) ~written =
    c_declarator st opening.span ~label:"name in parentheses"
      ~notes:
        [
          (match written with
          | Some written -> Help (Format.asprintf "write %s" written)
          | None ->
              Help
                "write a pointer to a function as a whole type before the \
                 name: for example, `int (*f)(int)` is `int(int)* f`");
        ]

  (* `int[3] xs`, from the tokens of `int xs[3]` *)
  let respelled st ~ty ~suffix ~name =
    Format.asprintf "`%a%s %a`" (pp_spelled st) ty suffix (pp_spelled st)
      { first = name; last = name + 1 }

  let c_array_declarator_error st ~brackets ~notes =
    c_declarator st (span_of st brackets) ~label:"brackets after the name"
      ~notes

  let sized_array_declarator st ~brackets ~ty ~name =
    c_array_declarator_error st ~brackets
      ~notes:
        [
          Help
            (Format.asprintf "write the length in the type, before the name: %s"
               (respelled st ~ty ~suffix:(spelled st brackets) ~name));
        ]

  let pointer_parameter_help st ~ty ~name : Source.Diagnostic.note =
    Help
      (Format.asprintf
         "write %s for the pointer that C makes of an array parameter"
         (respelled st ~ty ~suffix:"*" ~name))

  (* C adjusts `int xs[3]` to a pointer, and `int[3] xs` is an array passed
     by value, so neither is said to be what was meant. *)
  let sized_array_parameter st ~brackets ~ty ~name =
    c_array_declarator_error st ~brackets
      ~notes:
        [
          Help
            (Format.asprintf "write %s for an array, which is passed by value"
               (respelled st ~ty ~suffix:(spelled st brackets) ~name));
          pointer_parameter_help st ~ty ~name;
        ]

  let slice_help st ~ty ~name : Source.Diagnostic.note =
    Help
      (Format.asprintf "write %s for a slice, which is a pointer and a length"
         (respelled st ~ty ~suffix:"[]" ~name))

  let counted_array_help st ~ty ~name : Source.Diagnostic.note =
    Help
      (Format.asprintf
         "write %s for an array that takes its length from its initializer"
         (respelled st ~ty ~suffix:"[*]" ~name))

  let array_of_initializer st ~brackets ~ty ~name =
    c_array_declarator_error st ~brackets
      ~notes:[ counted_array_help st ~ty ~name ]

  let array_without_length st ~brackets ~ty ~name =
    c_array_declarator_error st ~brackets
      ~notes:[ counted_array_help st ~ty ~name; slice_help st ~ty ~name ]

  (* At what follows the brackets of `int a[]`. *)
  let unsized_array_variable st ~brackets ~ty ~name =
    if at st Token.Eq then array_of_initializer st ~brackets ~ty ~name
    else array_without_length st ~brackets ~ty ~name

  let unsized_array_parameter st ~brackets ~ty ~name =
    c_array_declarator_error st ~brackets
      ~notes:[ slice_help st ~ty ~name; pointer_parameter_help st ~ty ~name ]

  let flexible_array_member st ~brackets ~ty ~name =
    error_at st (span_of st brackets) ~label:"flexible array member"
      ~notes:
        [
          Note
            (Format.asprintf
               "%s is a slice (a pointer and a length), not storage at the end \
                of the struct"
               (respelled st ~ty ~suffix:"[]" ~name));
        ]
      "flexible array members are not supported yet"

  let array_declarator_on_type_name st ~brackets =
    c_array_declarator_error st ~brackets
      ~notes:[ Help "write the brackets in the type, after the `=`" ]

  (* What to write for C's declarator depends on what is declared and on
     whether a length is given. *)
  let c_array_declarator_with_help st declaring ~brackets ~length ~name =
    match (declaring, length) with
    | (Variable ty | Member ty), Sized ->
        sized_array_declarator st ~brackets ~ty ~name
    | Parameter ty, Sized -> sized_array_parameter st ~brackets ~ty ~name
    | Variable ty, Unsized -> unsized_array_variable st ~brackets ~ty ~name
    | Parameter ty, Unsized -> unsized_array_parameter st ~brackets ~ty ~name
    | Member ty, Unsized -> flexible_array_member st ~brackets ~ty ~name
    | Type_name, (Sized | Unsized) -> array_declarator_on_type_name st ~brackets

  (* A bracket that is not closed is reported, and only its length is read. *)
  let rec array_declarator_brackets st =
    match (nth st 0, closing st (position st)) with
    | Token.LBracket, Some _ ->
        balanced st;
        array_declarator_brackets st
    | Token.LBracket, None ->
        bracketed st E.constant_expr;
        Unclosed
    | _ -> Closed

  (* `int x [[deprecated]] = 1;`, where C23 allows them too. In
     `int x [[deprecated]], y;` they are about `x` alone. *)
  let attributes_after_name st declaring =
    let help =
      match declaring with
      | Variable _ | Parameter _ | Member _ -> "write them before the type"
      | Type_name -> "write them before `type`"
    in
    let first = position st in
    let m = open_ st in
    ignore (Attrs.attributes st);
    finish st m C.ErrorTree;
    error_at st
      (span_of st { first; last = position st })
      ~label:"unexpected attributes" ~notes:[ Help help ]
      "attributes after the name are not supported"

  (* `struct [[nodiscard]] { ... }`: C23 has them before the tag, and there are no
     tags here. *)
  let attributes_after_keyword st ~keyword =
    if Attrs.at_attributes st then (
      let first = position st in
      let m = open_ st in
      ignore (Attrs.attributes st);
      finish st m C.ErrorTree;
      error_at st
        (span_of st { first; last = position st })
        ~label:"unexpected attributes"
        ~notes:
          [
            Help
              (Format.asprintf
                 "write them before `type`, as in `[[nodiscard]] type T = %s { \
                  ... };`"
                 keyword);
          ]
        (Format.asprintf "attributes after `%s` are not supported" keyword))

  (* `name[3]`, `name[]`: C's declarator, after the name. With a bracket that
     is not closed there is nothing to respell, and that is the one error. *)
  let c_array_declarator st declaring ~name =
    let length = if nth st 1 = Token.RBracket then Unsized else Sized in
    let first = position st in
    let m = open_ st in
    let closed = array_declarator_brackets st in
    finish st m C.ErrorTree;
    match closed with
    | Closed ->
        let brackets = { first; last = position st } in
        c_array_declarator_with_help st declaring ~brackets ~length ~name
    | Unclosed -> ()

  let storage_class_on_member st =
    error st ~label:"unexpected storage class"
      (Format.asprintf "a member cannot be %a" pp_described (nth st 0))

  let variadic_not_last st =
    error st ~label:"expected `)` after `...`"
      "`...` must be the last parameter"

  let void_params st =
    error st ~label:"not part of the language"
      ~notes:[ Help "write `()` for a function with no parameters" ]
      "`(void)` is not supported"

  let variadic_alone st =
    error st ~label:"expected a parameter before this"
      "`...` without a parameter before it"

  let variadic_definition st =
    error st ~label:"not supported yet"
      ~notes:[ Note "a variadic function from a C header can still be called" ]
      "a function with `...` cannot be declared yet"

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
          let suffix =
            Format.asprintf "%a*" (pp_spelled st)
              { params with last = position st }
          in
          Some (respelled st ~ty ~suffix ~name:(first + 2))
      | (Some _ | None), _ -> None
    in
    c_function_pointer_declarator st opening ~written;
    finish st m C.ErrorTree

  let declared_name st declaring =
    match (nth st 0, nth st 1) with
    | Token.Ident _, _ ->
        let name = position st in
        advance st;
        if Attrs.at_attributes st then attributes_after_name st declaring;
        if at st Token.LBracket then c_array_declarator st declaring ~name;
        Named
    | Token.LParen, Token.Star ->
        function_pointer_declarator st declaring;
        Named
    | k, follower when is_keyword k && name_follower follower ->
        skip_expected_name st "a name";
        Named
    | _ -> Unnamed

  let first a b = match a with Some _ -> a | None -> b

  (* What a type is, from whether it had a tag that was rejected and from the
     last of its suffixes. *)
  let kind_of tag last =
    match (tag, last) with
    | Rejected, _ -> Rejected_tag
    | Accepted, Parameters -> Function_type
    | Accepted, (Bracket | Neither) -> Other_type

  let rec type_ st = ignore (read_type st)

  and type_in_definition st =
    (read_type st).qualifier |> Option.iter (qualified_definition st)

  and type_kind st = (read_type st).kind

  (* Gives the first qualifier of the whole type, and not of what it points to:
     that of [int* const], and none for [const int*]. *)
  and read_type st =
    nested st
      ~too_deep:(fun () ->
        ignore (skip_element st);
        { qualifier = None; kind = Other_type })
      (fun () ->
        let m = open_ st in
        let before = qualifiers st in
        let start = mark st in
        let tag = specifier st in
        let after = qualifiers st in
        let { qualifier; last } =
          suffixes st ~start ~previous:Neither ~qualifier:(first before after)
        in
        finish st m C.Type;
        { qualifier; kind = kind_of tag last })

  and qualifiers st =
    let start = current st in
    if at_qualifier st then (
      qualifier st;
      ignore (qualifiers st);
      Some start)
    else None

  and qualifier st =
    match nth st 0 with
    | Token.Atomic -> unsupported_with_argument st
    | _ -> advance st

  and specifier st =
    match nth st 0 with
    | Token.Struct | Union -> struct_or_union st
    | Enum -> enum st
    | _ ->
        untagged_specifier st;
        Accepted

  and untagged_specifier st =
    match nth st 0 with
    | Token.Ident _ -> name st
    | Typeof | Typeof_unqual -> typeof st
    | Atomic -> unsupported_with_argument st
    | k when basic_first k -> basic st
    | _ -> expected st "a type"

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
    if at st Token.Lt then type_args st;
    finish st m C.TyName

  and type_args st =
    let m = open_ st in
    delimited st ~missing_comma:End_of_list ~emptiness:Not_empty ~close:Token.Gt
      ~first:(fun k -> k = Token.Auto || type_first k)
      ~what:"a type argument" type_arg;
    finish st m C.TypeArgs

  and type_arg st =
    if at st Token.Auto then ignore (leaf st C.AutoArg) else type_ st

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
      finish st m C.TyEnumUnion;
      Rejected)
    else tagged st m ~keyword:"enum union" ~kind:C.TyEnumUnion ~body

  (* After `struct`, `union`, `enum` or `enum union`: a body, or a tag from a C
     header, `m::name`. *)
  and tagged st m ~keyword ~body ~kind =
    attributes_after_keyword st ~keyword;
    match (nth st 0, nth st 1) with
    | Token.Ident _, Token.ColonColon -> tag st m
    | Token.Ident _, (Token.LBrace | Token.Colon) ->
        native_tag st ~keyword;
        advance st;
        body st;
        finish st m kind;
        Rejected
    | Token.Ident _, _ ->
        tag_without_module st ~keyword;
        advance st;
        finish st m C.TyTag;
        Rejected
    | _ ->
        body st;
        finish st m kind;
        Accepted

  and tag st m =
    path st;
    let tag = if at st Token.LBrace then body_after_tag st else Accepted in
    finish st m C.TyTag;
    tag

  and body_after_tag st =
    let m = open_ st in
    tag_with_body st;
    balanced st;
    finish st m C.ErrorTree;
    Rejected

  and enum_base st = if eat st Token.Colon then type_ st

  and member_list ~emptiness st =
    if at st Token.LBrace then (
      let m = open_ st in
      bracketed st (members ~emptiness);
      finish st m C.MemberList)
    else expected_opening st Token.LBrace

  and members ~emptiness st =
    (match emptiness with
    | Not_empty -> if at st Token.RBrace then expected st "a member"
    | May_be_empty -> ());
    let first = position st in
    while not (members_end st ~first) do
      if member_first st then member st
      else if Directive.at_removed st then
        Directive.skip_directive st (open_ st)
      else skip_unexpected st "a member"
    done

  (* A keyword that starts a declaration or a statement is taken to come
     after a `}` that is missing, unless it is a storage class that by its
     layout goes with the members, the first of which is at [first].

       type S = struct {
           int x;
           static int y;     in line with `x`: a member, and `static` is wrong
       static int z;         further left: the struct ended before this *)
  and members_end st ~first =
    at st Token.RBrace || at_eof st
    || recovery_keyword (nth st 0)
       && (not (at st Token.Static_assert))
       && not (storage_first (nth st 0) && continues_from st first)

  and member_first st =
    match nth st 0 with
    | Token.Alignas | Static_assert -> true
    | k -> type_first k || storage_first k || Attrs.at_attributes st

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
      let kind = type_kind st in
      let ty = { first; last = position st } in
      if not (at st Token.Semi && needs_no_name st kind ~specifier) then
        member_declarators st ~ty;
      expect_semi st;
      finish st m C.Member)

  (* C23's anonymous structure or union: a member whose type is a `struct` or
     `union` body and nothing else needs no name. *)
  and needs_no_name st kind ~specifier =
    match (kind, specifier, previous st) with
    | Rejected_tag, _, _ -> true
    | (Function_type | Other_type), (Token.Struct | Token.Union), Some RBrace ->
        true
    | (Function_type | Other_type), _, _ -> false

  and member_declarators st ~ty =
    member_declarator st ~ty;
    while eat st Token.Comma do
      member_declarator st ~ty
    done

  and member_declarator st ~ty =
    let m = open_ st in
    (match (declared_name st (Member ty), nth st 0) with
    | Named, _ | Unnamed, Token.Colon -> ()
    | Unnamed, _ -> expected_member_name st);
    if eat st Token.Colon then E.constant_expr st;
    finish st m C.MemberDeclarator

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
    E.parenthesised_operand st;
    finish st m C.TyTypeof

  and alignas st =
    let m = open_ st in
    advance st;
    E.parenthesised_operand st;
    finish st m C.Alignas

  (* [qualifier] is that of the type so far. An array has the one of its
     elements, and any other suffix makes a type with none. [start] is the mark
     of the specifier:

       const int          const
       const int[3]       const
       const int[3]*      none, as the pointer can change *)
  and suffixes st ~start ~previous ~qualifier =
    let suffixes = suffixes ~start in
    match (nth st 0, nth st 1) with
    | Token.Star, _ ->
        ignore (leaf st C.PointerSuffix);
        suffixes st ~previous:Neither ~qualifier:None
    | Token.Question, _ ->
        ignore (leaf st C.OptionalSuffix);
        suffixes st ~previous:Neither ~qualifier:None
    | Token.QuestionQuestion, _ ->
        optional_twice st;
        ignore (leaf st C.ErrorTree);
        suffixes st ~previous:Neither ~qualifier:None
    | Token.LBracket, Token.RBracket ->
        array_suffix st;
        suffixes st ~previous:Bracket ~qualifier:None
    | Token.LBracket, _ ->
        array_suffix st;
        suffixes st ~previous:Bracket ~qualifier
    | Token.LParen, Token.Star -> { qualifier; last = previous }
    | Token.LParen, _ ->
        fn_suffix st;
        if at st Token.ColonColon then (
          application_in_path st ~start;
          suffixes st ~previous:Neither ~qualifier:None)
        else suffixes st ~previous:Parameters ~qualifier:None
    | _ when at_qualifier st ->
        let added = qualifiers st in
        qualifiers_after_suffix st ~previous;
        suffixes st ~previous:Neither ~qualifier:(first qualifier added)
    | _ -> { qualifier; last = previous }

  (* `f(a)::T` can only be a member of a functor application. All of it is the
     error, as `f` is not a type and `a` is not one of a parameter. *)
  and application_in_path st ~start =
    let m = open_before st start in
    Unnamed_application.in_path st;
    if at st Token.Lt then type_args st;
    finish st m C.ErrorTree

  and qualifiers_after_suffix st ~previous =
    match previous with
    | Bracket -> if at st Token.LBracket then qualifier_in_array_run st
    | Parameters | Neither -> ()

  and array_suffix st =
    let m = open_ st in
    bracketed st array_length;
    finish st m C.ArraySuffix

  and array_length st =
    match (nth st 0, nth st 1) with
    | Token.RBracket, _ -> ()
    | Token.Star, Token.RBracket -> advance st
    | _ -> E.expr st

  and fn_suffix st =
    let m = open_ st in
    params st ~variadic:Variadic_allowed;
    finish st m C.FnSuffix

  (* The attributes after the parentheses are about the type of the function. *)
  and params st ~variadic =
    bracketed st (fun st ->
        match (nth st 0, nth st 1) with
        | Token.Void, Token.RParen ->
            void_params st;
            ignore (leaf st C.ErrorTree)
        | _ -> param_items st ~variadic);
    ignore (Attrs.attributes st)

  and param_items ~variadic st =
    let rec go ~seen =
      if at st Token.RParen || at_eof st then ()
      else if at st Token.Ellipsis then (
        variadic_param st ~variadic ~seen;
        go ~seen)
      else if type_first (nth st 0) || Attrs.at_attributes st then (
        param st;
        if at st Token.RParen then ()
        else if eat st Token.Comma then (
          element_after_comma st ~close:Token.RParen ~what:"a parameter";
          go ~seen:Some_params)
        else after_param st ~go:(fun () -> go ~seen:Some_params))
      else if list_recovery (nth st 0) then ()
      else (
        skip_expected st "a parameter";
        ignore (skip_to_comma st ~close:Token.RParen);
        go ~seen)
    in
    go ~seen:No_params

  (* A parameter that neither a comma nor the `)` follows. *)
  and after_param st ~go =
    expected st "`,` or `)`";
    match skip_to_comma st ~close:Token.RParen with
    | Resynced -> go ()
    | Not_resynced -> ()

  and variadic_param st ~variadic ~seen =
    (match (variadic, seen) with
    | Variadic_unsupported, (No_params | Some_params) -> variadic_definition st
    | Variadic_allowed, No_params -> variadic_alone st
    | Variadic_allowed, Some_params -> ());
    ignore (leaf st C.Variadic);
    if not (at st Token.RParen) then (
      variadic_not_last st;
      ignore (eat st Token.Comma))

  and param st =
    let m = open_ st in
    ignore (Attrs.attributes st);
    let first = position st in
    type_ st;
    ignore (declared_name st (Parameter { first; last = position st }));
    finish st m C.Param

  (* A path, then `[e]` and `(a, b)` groups whose arguments are of the same
     form: one node that is a type or an expression. *)
  and type_or_expr_node st =
    nested st
      ~too_deep:(fun () -> ignore (skip_element st))
      (fun () -> type_or_expr_node_at st)

  and type_or_expr_node_at st =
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
    bracketed st E.expr;
    finish st m C.NeutralIndex

  and neutral_args st =
    let m = open_ st in
    delimited st ~close:Token.RParen ~first:is_ident ~what:"an argument"
      type_or_expr_node;
    finish st m C.NeutralArgs

  and type_or_expr st ~stop =
    if type_only_first (nth st 0) then (
      type_ st;
      Type_operand)
    else if is_ident (nth st 0) then name_operand st ~stop
    else (
      E.expr st;
      Expr_operand)

  (* An operand that starts with a name is a type when a type and then a
     [stop] token are there, and an expression otherwise. What is
     [Operator_like] is an expression, as in C where `a` is a variable. *)
  and name_operand st ~stop =
    match Lookahead.type_before st (position st) ~stop with
    | Some { shape = Type_only; stop = _ } ->
        type_ st;
        Type_operand
    | Some { shape = Name_like | Call_like; stop = _ } ->
        type_or_expr_node st;
        Either_operand
    | Some { shape = Operator_like; stop = _ } | None ->
        E.expr st;
        Expr_operand
end
