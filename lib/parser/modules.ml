open Machinery
open Grammar_intf
module C = Cst

module Make (T : TYPES) (E : EXPR) (D : DECL) = struct
  (* These two say which forms are complete without a body: only a functor with
     a module type, `module f(p : S) : T;`. *)
  type parameters = Functor | Not_functor
  type ascribed = Ascribed | Unascribed

  let use_functor : Source.Diagnostic.note =
    Help "use a functor, which takes modules: `module f(p : S) { ... }`"

  let ocaml_syntax st syntax ~help =
    error st ~label:"OCaml syntax" ~notes:[ Help help ]
      (Format.asprintf "`%s` is not supported" syntax)

  let module_in_function st =
    error st ~label:"not at module level"
      "cannot declare a module inside a function"

  let dot_in_module_path st =
    error st ~label:"expected `::`"
      ~notes:[ Note "`.` accesses a member of a value" ]
      "expected `::` in a module path, found `.`"

  let parameters_on_module_type st =
    error st ~label:"unexpected parameters"
      ~notes:
        [
          use_functor;
          Help
            "define an abstract type of a module type where the module type is \
             used: `S<N = T>`";
        ]
      "a module type cannot have parameters"

  let type_parameters_on_module st =
    error st ~label:"unexpected type parameters" ~notes:[ use_functor ]
      "a module cannot have type parameters"

  let ocaml_with_type st =
    ocaml_syntax st "with type"
      ~help:"define the abstract type in angle brackets: `S<N = T>`"

  let malformed_type_binding st ~label =
    error st ~label
      ~notes:[ Help "write a type binding as `name = type`" ]
      "invalid type binding"

  let functor_parameter_without_type st parameter ~written =
    error_at st (span_of st parameter) ~label:"missing a module type"
      ~notes:
        [
          Help
            (Format.asprintf "write `%s`"
               (Option.value written ~default:"name : S"));
        ]
      "functor parameter without a module type"

  let argument_not_a_module_path st argument =
    error_at st (span_of st argument) ~label:"not a module path"
      "expected a module path as a functor argument"

  let ocaml_functor st =
    ocaml_syntax st "functor"
      ~help:"write the parameters after the name: `module f(p : S) { ... }`"

  let ocaml_struct st =
    ocaml_syntax st "struct ... end"
      ~help:"write the body in braces after the name: `module m { ... }`"

  let body_after_eq st =
    error st ~label:"unexpected body"
      ~notes:[ Help "remove the `=`: `module m { ... }`" ]
      "module body after `=`"

  let functor_bound st =
    error st ~label:"expected a body"
      ~notes:[ Help "write the body in braces: `module f(p : S) { ... }`" ]
      "a functor cannot be bound with `=`"

  let functor_without_module_type st =
    error st ~label:"missing a module type"
      ~notes:
        [ Help "write the module type of its body: `module f(p : S) : T;`" ]
      "functor declared without a body or a module type"

  let module_without_body st =
    error st ~label:"expected `{ ... }` or `=`"
      ~notes:
        [
          Note
            "only a functor can be declared without its body: `module f(p : S) \
             : T;`";
        ]
      "module without a body"

  let case_without_module st =
    error st ~label:"not a module expression"
      ~notes:
        [
          Note
            "a `switch` after `module m =` selects a module: `case \
             target::OS_LINUX: #include \"os_linux\";`";
        ]
      "expected a module expression in a case of a module `switch`"

  let stacked_module_case st =
    error st ~label:"second label"
      ~notes:[ Help "write the module expression after each label" ]
      "multiple labels on one case of a module `switch`"

  let using_in_function st =
    error st ~label:"not at module level" "`using` inside a function"

  let using_without_module st =
    error_at st
      (span_of st { first = position st - 1; last = position st })
      ~label:"expected a path"
      ~notes:
        [
          Help
            "write `using m::name;` for one name of the module `m`, or `using \
             module m;` for every name";
        ]
      "`using` without a module"

  let cpp_type_alias st =
    error st ~label:"C++ syntax"
      ~notes:[ Help "use `type`: `type N = T;`" ]
      "cannot define a type with `using`"

  let cpp_using_namespace st =
    error st ~label:"unexpected second name"
      ~notes:[ Help "use `using module m;` to bring in every name of a module" ]
      "expected one path after `using`"

  let using_star st path =
    error st ~label:"not a name"
      ~notes:
        [
          Help
            (Format.asprintf
               "use `using module %a;` to bring in every name of the module"
               (pp_spelled st) path);
        ]
      "expected a name after `::`, found `*`"

  let expected_body_or_binding st = expected st "`{` or `=`"
  let expected_case st = expected st "`case` or `default`"

  (* What can follow the name of a module or a module type. A keyword before
     one of these was meant as a name. *)
  let name_follower : Token.kind -> bool = function
    | Token.LBrace | Eq | LParen | Colon | Semi | Lt -> true
    | _ -> false

  let declared_name st what =
    match (nth st 0, nth st 1) with
    | Token.Ident _, _ -> advance st
    | k, follower when is_keyword k && name_follower follower ->
        skip_expected_name st what
    | _ -> expected_name st what

  (* `a.b`, where `a::b` is meant *)
  let dotted_names st =
    let m = open_ st in
    dot_in_module_path st;
    while (at st Token.Dot || at st Token.ColonColon) && is_ident (nth st 1) do
      advance_n st 2
    done;
    finish st m C.ErrorTree

  let module_path st =
    path st;
    if at st Token.Dot && is_ident (nth st 1) then dotted_names st

  let braced_declarations st = bracketed st D.declaration_list

  let type_binding st =
    let m = open_ st in
    advance st;
    if eat st Token.Eq then T.type_ st
    else malformed_type_binding st ~label:"no `=`";
    finish st m C.TypeBinding

  (* `S<int>`: a type where a binding should be. *)
  let unnamed_type_binding st =
    let m = open_ st in
    malformed_type_binding st ~label:"no name";
    T.type_ st;
    finish st m C.ErrorTree

  let not_a_type_binding st what =
    if type_only_first (nth st 0) then unnamed_type_binding st
    else skip_expected_name st what

  let type_bindings st =
    let m = open_ st in
    delimited st ~skip:not_a_type_binding ~missing_comma:End_of_list
      ~emptiness:Not_empty ~close:Token.Gt ~first:is_ident
      ~what:"a type binding" type_binding;
    finish st m C.TypeBindings

  (* `S with type N = T`, which is written `S<N = T>` *)
  let with_type st =
    let m = open_ st in
    ocaml_with_type st;
    advance_n st 2;
    if is_ident (nth st 0) then type_binding st;
    finish st m C.ErrorTree

  let named_module_type st =
    let m = open_ st in
    module_path st;
    if at st Token.Lt then (
      type_bindings st;
      finish st m C.MtWith)
    else finish st m C.MtPath;
    if is_ident (nth st 0) && nth st 1 = Token.Type then with_type st

  let module_type_body st =
    let m = open_ st in
    braced_declarations st;
    finish st m C.MtBody

  let module_type st =
    match nth st 0 with
    | Token.Ident _ -> named_module_type st
    | Token.LBrace -> module_type_body st
    | _ -> expected st "a module type"

  let ascription st =
    let m = open_ st in
    advance st;
    module_type st;
    finish st m C.ModuleAscription

  let argument_end : Token.kind -> bool = function
    | Token.Comma | RParen -> true
    | k -> stmt_end k

  (* `S p`, C's order: the name is the second of two names. *)
  let c_order st ~first =
    if is_ident (nth st 0) && argument_end (nth st 1) then
      Some
        (Format.asprintf "%a : %a" (pp_spelled st)
           { first = first + 1; last = first + 2 }
           (pp_spelled st)
           { first; last = first + 1 })
    else None

  (* `p` alone, or C's order, `S p` *)
  let untyped_param st ~first =
    let written = c_order st ~first in
    if not (argument_end (nth st 0)) then (
      let m = open_ st in
      skip_until st ~stop:argument_end;
      finish st m C.ErrorTree);
    functor_parameter_without_type st { first; last = position st } ~written

  let functor_param st =
    let m = open_ st in
    let first = position st in
    if is_ident (nth st 0) then advance st
    else skip_expected_name st "a functor parameter";
    if eat st Token.Colon then module_type st else untyped_param st ~first;
    finish st m C.FunctorParam

  (* `int : S`: a keyword that was meant as a parameter's name. *)
  let not_a_functor_param st what =
    if is_keyword (nth st 0) && nth st 1 = Token.Colon then functor_param st
    else skip_expected_name st what

  let functor_params st =
    let m = open_ st in
    delimited st ~skip:not_a_functor_param ~emptiness:Not_empty
      ~close:Token.RParen ~first:is_ident ~what:"a functor parameter"
      functor_param;
    finish st m C.FunctorParams

  let module_expr_first : Token.kind -> bool = function
    | Token.Ident _ | Macro_name _ | Switch -> true
    | _ -> false

  let other_argument st start ~first =
    let m = open_before st start in
    skip_until st ~stop:argument_end;
    argument_not_a_module_path st { first; last = position st };
    finish st m C.ErrorTree

  (* An argument is a module path and nothing else. *)
  let module_arg st =
    let start = mark st and first = position st in
    if is_ident (nth st 0) then module_path st;
    match nth st 0 with
    | k when argument_end k && position st > first -> ()
    | Token.LParen when position st > first ->
        Undecided.application_as_argument st start ~first
    | _ -> other_argument st start ~first

  let module_arg_first k = expr_first k && k <> Token.LBrace

  let module_args st =
    let m = open_ st in
    delimited st ~trailing_comma:Trailing_rejected ~emptiness:Not_empty
      ~close:Token.RParen ~first:module_arg_first ~what:"a module path"
      module_arg;
    finish st m C.ModuleArgs

  (* `functor (p : S) -> ...`: a name applied to what is a parameter. *)
  let at_ocaml_functor st =
    match (nth st 0, nth st 1, nth st 2, nth st 3) with
    | Token.Ident _, Token.LParen, Token.Ident _, Token.Colon -> true
    | _ -> false

  (* What another language writes here: reported, and skipped to the end of the
     declaration. *)
  let rejected_to_end st report =
    let m = open_ st in
    report st;
    advance st;
    skip_until st ~stop:stmt_end;
    finish st m C.ErrorTree

  (* `a::b` or `f(a)`. *)
  let path_or_application st =
    let m = open_ st in
    module_path st;
    if at st Token.LParen then (
      module_args st;
      finish st m C.MeApply;
      if at st Token.ColonColon then Undecided.application_in_path st)
    else finish st m C.MePath

  let macro st =
    E.macro_invocation st;
    if at st Token.Lt then D.reject_c_header_name st

  let rec module_expr st =
    nested st
      ~too_deep:(fun () -> ignore (skip_element st))
      (fun () -> module_expr_at st)

  and module_expr_at st =
    match nth st 0 with
    | Token.Ident _ when at_ocaml_functor st -> rejected_to_end st ocaml_functor
    | Token.Ident _ -> path_or_application st
    | Macro_name _ -> macro st
    | Switch -> module_switch st
    | Struct -> rejected_to_end st ocaml_struct
    | LBrace -> body_in_binding st
    | _ -> expected st "a module expression"

  and body_in_binding st =
    let m = open_ st in
    body_after_eq st;
    braced_declarations st;
    finish st m C.ErrorTree

  (* A module expression and the `;` after it. A preprocessor directive has
     no `;`. *)
  and bound_module st =
    if Directive.at_removed st then (
      ignore (Directive.skip_directive_in_expression st);
      ignore (eat st Token.Semi))
    else (
      module_expr st;
      expect_semi st)

  and module_switch st =
    let m = open_ st in
    advance st;
    switch_condition st;
    if at st Token.LBrace then bracketed st module_cases
    else (
      expected_opening st Token.LBrace;
      if case_label_first (nth st 0) then unbraced_cases st);
    finish st m C.MeSwitch

  and switch_condition st =
    if at st Token.LParen then bracketed st E.constant_expr
    else unopened_condition st E.constant_expr

  and module_cases st =
    if at st Token.RBrace then expected_case st;
    case_list st

  and unbraced_cases st =
    case_list st;
    ignore (eat st Token.RBrace)

  and case_list st =
    while not (cases_end st) do
      if case_label_first (nth st 0) then module_case st else outside_case st
    done

  (* A keyword that starts a declaration and a line is taken to come after a
     `}` that is missing. *)
  and cases_end st =
    let k = nth st 0 in
    k = Token.RBrace || at_eof st
    || at_line_start st
       && (type_only_first k || recovery_keyword k)
       && not (case_label_first k)

  and module_case st =
    let m = open_ st in
    if eat st Token.Case then E.constant_expr st else advance st;
    expect st Token.Colon;
    if module_expr_first (nth st 0) then bound_module st
    else if case_label_first (nth st 0) then stacked_module_case st
    else not_a_module st;
    finish st m C.ModuleCase

  and case_end k = case_label_first k || k = Token.RBrace

  (* What is in a case and is no module expression, up to the next case. *)
  and not_a_module st =
    case_without_module st;
    if not (case_end (nth st 0)) then (
      let m = open_ st in
      skip_until st ~stop:case_end;
      finish st m C.ErrorTree)

  and outside_case st =
    let m = open_ st in
    expected_case st;
    advance st;
    skip_until st ~stop:case_end;
    finish st m C.ErrorTree

  let module_body st =
    let m = open_ st in
    braced_declarations st;
    finish st m C.ModuleBody

  (* `module type S<T>`, `module type S(p : X)` *)
  let rejected_parameters st report =
    let m = open_ st in
    report st;
    if at st Token.LParen then balanced st
    else (
      advance st;
      skip_until st ~stop:(fun k -> k = Token.Gt || list_recovery k);
      ignore (eat st Token.Gt));
    finish st m C.ErrorTree

  let module_type_declaration st m =
    declared_name st "a module type name";
    if at st Token.Lt || at st Token.LParen then
      rejected_parameters st parameters_on_module_type;
    (match nth st 0 with
    | Token.LBrace -> module_type_body st
    | Token.Eq ->
        advance st;
        module_type st;
        expect_semi st
    | Token.Ident _ ->
        expected_eq st;
        module_type st;
        expect_semi st
    | _ ->
        expected_body_or_binding st;
        expect_semi st);
    finish st m C.ModuleTypeDecl

  let binding st ~parameters =
    (match parameters with Functor -> functor_bound st | Not_functor -> ());
    advance st;
    bound_module st

  let without_body st ~parameters ~ascribed =
    (match (parameters, ascribed) with
    | Functor, Ascribed -> ()
    | Functor, Unascribed -> functor_without_module_type st
    | Not_functor, (Ascribed | Unascribed) -> module_without_body st);
    advance st

  (* What follows the name, the parameters and the module type of a module:

       module m { ... }          a body
       module m = e;             a module expression
       module f(p : S) : T;      nothing, for a functor defined elsewhere
       module m e;               a module expression with its `=` missing *)
  let definition st ~parameters ~ascribed =
    match nth st 0 with
    | Token.LBrace -> module_body st
    | Token.Eq -> binding st ~parameters
    | Token.Semi -> without_body st ~parameters ~ascribed
    | Token.Ident _ | Token.Macro_name _ | Token.Switch ->
        expected_eq st;
        bound_module st
    | _ ->
        expected_body_or_binding st;
        expect_semi st

  let rest_of_module_declaration st m =
    declared_name st "a module name";
    if at st Token.Lt then rejected_parameters st type_parameters_on_module;
    let parameters =
      if at st Token.LParen then (
        functor_params st;
        Functor)
      else Not_functor
    in
    let ascribed =
      if at st Token.Colon then (
        ascription st;
        Ascribed)
      else Unascribed
    in
    definition st ~parameters ~ascribed;
    finish st m C.ModuleDecl

  let rest_in_error st report =
    let m = open_ st in
    report st;
    skip_until st ~stop:stmt_end;
    finish st m C.ErrorTree

  (* The `{a, b}` of `using m::{a, b};`. *)
  let using_names st =
    let m = open_ st in
    delimited st ~skip:skip_expected_name ~emptiness:Not_empty
      ~close:Token.RBrace ~first:is_ident ~what:"a name" advance;
    finish st m C.UsingNames

  (* What follows the path, whose tokens are the range. *)
  let after_using_path st path =
    match (nth st 0, nth st 1) with
    | Token.ColonColon, Token.LBrace ->
        advance st;
        using_names st
    | Token.ColonColon, Token.Star ->
        rest_in_error st (fun st ->
            advance st;
            using_star st path)
    | Token.ColonColon, _ ->
        advance st;
        expected_name st "a name or `{`"
    | Token.Eq, _ -> rest_in_error st cpp_type_alias
    | Token.Ident _, _ when path.last - path.first = 1 ->
        rest_in_error st cpp_using_namespace
    | _ when path.last - path.first = 1 -> using_without_module st
    | _ -> ()

  let using_path st =
    let first = position st in
    module_path st;
    after_using_path st { first; last = position st }

  let using_declaration st m ~level =
    (match level with Block_level -> using_in_function st | File_level -> ());
    advance st;
    (match (nth st 0, nth st 1) with
    | Token.Module, Token.Ident _ ->
        advance st;
        module_path st
    | Token.Module, _ ->
        advance st;
        expected_name st "a module name"
    | Token.Ident _, _ -> using_path st
    | _ -> expected_name st "a name in a module or `module`");
    expect_semi st;
    finish st m C.UsingDecl

  let module_declaration st m ~level =
    (match level with Block_level -> module_in_function st | File_level -> ());
    advance st;
    if eat st Token.Type then module_type_declaration st m
    else rest_of_module_declaration st m
end
