open Module_contents_intf.Types
module Diagnostic = Source.Diagnostic
module Module_id = Symbol.Module_id

let pp_kind ppf = function
  | Function -> Format.pp_print_string ppf "a function"
  | Variable -> Format.pp_print_string ppf "a variable"
  | Type -> Format.pp_print_string ppf "a type"
  | Constant -> Format.pp_print_string ppf "a constant"

let declared_twice name span ~earlier =
  Diagnostic.redeclared ~what:"name" name span ~earlier

type declared_by = Interface | Module_type_of_functor | Module_type_of_module

let pp_declared_by ppf = function
  | Interface -> Format.pp_print_string ppf "the module's interface"
  | Module_type_of_functor ->
      Format.pp_print_string ppf "the module type of the functor"
  | Module_type_of_module ->
      Format.pp_print_string ppf "the module type of the module"

let hides_deprecated span
    { Module_contents.hidden_name = name; says = { text } } =
  let says = Option.map (fun text -> Diagnostic.Note text) text in
  Diagnostic.warning span
    ~label:(Format.asprintf "`%s` is deprecated in the module" name)
    ~notes:
      (Option.to_list says
      @ [ Help "write `[[deprecated]]` in the module type too" ])
    (Format.asprintf "the module type hides that `%s` is deprecated" name)

let already_defined ~declared_by name span =
  Diagnostic.error span ~label:"defined again here"
    (Format.asprintf "`%s` is already defined by %a" name pp_declared_by
       declared_by)

let extern_not_in_interface name span =
  Diagnostic.error span ~label:"not `extern` in the interface"
    ~notes:
      [
        Note "modules that see only the interface need to know it is C's";
        Help "declare it `extern` in the interface too";
      ]
    (Format.asprintf "`%s` is `extern` here but not in the module's interface"
       name)

let extern_only_in_interface name span =
  Diagnostic.error span ~label:"not `extern` here"
    ~notes:
      [
        Note "modules that see only the interface take it to be C's";
        Help
          "declare it `extern` here too, or remove `extern` from the interface";
      ]
    (Format.asprintf "`%s` is `extern` in the module's interface but not here"
       name)

let kind_differs ~declared_by name span ~declared_kind =
  Diagnostic.error span
    ~label:(Format.asprintf "expected %a" pp_kind declared_kind)
    (Format.asprintf "`%s` is declared as %a in %a" name pp_kind declared_kind
       pp_declared_by declared_by)

let never_defined name span =
  Diagnostic.error span ~label:"missing a definition"
    ~notes:[ Help "declare a function that is defined in C with `extern`" ]
    (Format.asprintf "`%s` is declared but not defined" name)

let interface_not_satisfied name kind =
  Diagnostic.file_error
    (Format.asprintf
       "missing definition of `%s`, %a that the module's interface declares"
       name pp_kind kind)

let not_defined ~what name =
  Diagnostic.file_error
    (Format.asprintf
       "missing definition of `%s`, a %s that the module's interface declares"
       name what)

let module_not_defined = not_defined ~what:"module"
let functor_not_defined = not_defined ~what:"functor"

let module_declared_here name span =
  Diagnostic.error span ~label:"missing a definition"
    ~notes:
      [
        Help
          (Format.asprintf "say which module it is: `module %s : S = a;`" name);
        Note "only an interface can declare a module by its module type alone";
      ]
    (Format.asprintf "module `%s` is declared but not defined" name)

let functor_declared_here name span =
  Diagnostic.error span ~label:"missing a body"
    ~notes:
      [
        Help "write its body in braces after the module type";
        Note "only an interface can declare a functor by its module type alone";
      ]
    (Format.asprintf "functor `%s` is declared but not defined" name)

let functor_body_in_interface span =
  Diagnostic.error span ~label:"defined here"
    ~notes:
      [
        Help
          "define it in the `.clm` file, and end the declaration with a `;` \
           after the module type";
      ]
    "functor defined in an interface"

let module_body_in_interface name span =
  Diagnostic.error span ~label:"defined here"
    ~notes:
      [
        Help
          (Format.asprintf
             "declare it by its module type, as `module %s : S;`, and define \
              it in the `.clm` file"
             name);
      ]
    "module defined in an interface"

let module_body_in_module_type name span =
  Diagnostic.error span ~label:"defined here"
    ~notes:
      [
        Help
          (Format.asprintf "declare it by its module type, as `module %s : S;`"
             name);
      ]
    "module defined in a module type"

let functor_body_in_module_type name span =
  Diagnostic.error span ~label:"defined here"
    ~notes:
      [
        Help
          (Format.asprintf
             "declare it by its module type, as `module %s(elem : S) : T;`" name);
      ]
    "functor defined in a module type"

let initializer_in ~place span =
  Diagnostic.error span ~label:"not allowed here"
    ~notes:[ Help "give the variable its value where the module defines it" ]
    (Format.asprintf "variable with an initializer in %s" place)

let abstract_type_in_module span =
  Diagnostic.error span ~label:"missing a definition"
    ~notes:[ Help "define it with `type N = T;`" ]
    "abstract type outside of an interface or a module type"

let body_in_interface span =
  Diagnostic.error span ~label:"defined here"
    ~notes:[ Help "define it in the `.clm` file" ]
    "function defined in an interface"

let constexpr_without_body_in_interface span =
  Diagnostic.error span ~label:"missing a body"
    ~notes:[ Help "define it here, as other modules run it at compile time" ]
    "`constexpr` function declared without a body in an interface"

let body_in_module_type span =
  Diagnostic.error span ~label:"defined here"
    ~notes:[ Help "define it in the modules that have this type" ]
    "function defined in a module type"

let extern_with ~what name_of span =
  Diagnostic.error span
    ~label:(Format.asprintf "cannot have %s" what)
    ~notes:
      [
        Note "`extern` declares what is defined outside of the program";
        Help "remove `extern` if this module defines it";
      ]
    (Format.asprintf "`extern` %s with %s" name_of what)

let extern_with_body = extern_with ~what:"a body" "function"
let extern_with_initializer = extern_with ~what:"an initializer" "variable"

let constant_without_value span =
  Diagnostic.error span ~label:"missing a value"
    ~notes:[ Help "give it its value here, as in `constexpr int N = 4;`" ]
    "a constant needs a value"

let repeated_specifier (token : Token.t) ~(first : Token.t) =
  Diagnostic.error token.span ~label:"written again here"
    ~notes:[ Help "remove one of them" ]
    ~related:[ (first.span, "first written here") ]
    (Format.asprintf "duplicate `%a` specifier" Token.pp_kind token.kind)

let cannot_combine (token : Token.t) ~(first : Token.t) ~notes =
  Diagnostic.error token.span ~notes
    ~label:(Format.asprintf "not allowed with `%a`" Token.pp_kind first.kind)
    ~related:
      [ (first.span, Format.asprintf "`%a` here" Token.pp_kind first.kind) ]
    (Format.asprintf "cannot combine `%a` with `%a`" Token.pp_kind token.kind
       Token.pp_kind first.kind)

let contradicting_specifier = cannot_combine ~notes:[]

let auto_beside_type =
  cannot_combine
    ~notes:
      [
        Note "`auto` goes with another specifier only in the place of a type";
        Help "remove `auto`, as the type is written";
      ]

let extern_in_functor span =
  Diagnostic.error span ~label:"declared in the body of a functor"
    ~notes:
      [
        Note
          "each application of a functor has functions and variables of its \
           own, and C has only one of this name";
        Help "declare it outside of the functor";
      ]
    "`extern` declaration in a functor"

let module_not_found module_name span =
  let error name ~notes =
    Diagnostic.error span ~label:"module not found" ~notes
      (Format.asprintf "cannot find `%s.clmi` or `%s.clm`" name name)
  in
  match module_name with
  | Beside name -> error name ~notes:[]
  | In_include_paths name ->
      error name
        ~notes:
          [
            Note
              "a name in angle brackets is looked for in the `-I` directories";
          ]

let headers_failed errors span =
  Diagnostic.error span ~label:"cannot be read as C"
    ~notes:(List.map (fun error -> Diagnostic.Note error) errors)
    "failed to read C headers"

let include_cycle ids span =
  let files = List.map (fun id -> Symbol.Named_file.Module id) ids in
  Diagnostic.error span ~label:"part of the cycle"
    ~notes:
      [
        Note
          (files
          |> List.map (Symbol.Named_file.distinguishing_names files)
          |> String.concat " includes ");
      ]
    "cycle detected when including a module"

let source_extension extension span =
  Diagnostic.error span
    ~label:(Format.asprintf "unexpected `%s`" extension)
    ~notes:
      [
        Help
          (Format.asprintf "include the module without its extension, `%s`"
             extension);
      ]
    "unexpected extension in the name of a module"

let several_modules span =
  Diagnostic.error span ~label:"more than one name"
    ~notes:[ Note "only C headers can be included together" ]
    "cannot include several modules at once"

let malformed_include span =
  Diagnostic.error span
    ~label:"expected the name of a module or a header as a plain string"
    "invalid argument to `#include`"

let not_declared name span =
  Diagnostic.error span ~label:"not found in this scope"
    (Format.asprintf "cannot find `%s` in this scope" name)

let not_in_module name span ~module_name =
  Diagnostic.error span
    ~label:(Format.asprintf "not found in `%s`" module_name)
    (Format.asprintf "cannot find `%s` in module `%s`" name module_name)

let unusable_macro name reason span =
  let label, what, note =
    match reason with
    | Has_parameters ->
        ( "macro with parameters",
          "with parameters",
          Diagnostic.Note
            "its parameters have no types, so it cannot be imported as a \
             function" )
    | No_usable_expression ->
        ( "not a usable expression",
          "that does not expand to a usable expression",
          Note
            "a macro of a C header is imported as the expression it expands to"
        )
  in
  Diagnostic.error span ~label ~notes:[ note ]
    (Format.asprintf "cannot use `%s`, a macro %s" name what)

let mark_text = function
  | Marked_unavailable -> "unavailable"
  | Marked_error -> "error"

let header_says { text; _ } =
  if String.equal text "" then []
  else [ Diagnostic.Note ("the header says: " ^ text) ]

let unusable reason span =
  match reason with
  | Not_implemented what -> Diagnostic.not_implemented span what
  | Forbidden ({ name; mark; _ } as forbidden) ->
      let mark = mark_text mark in
      Diagnostic.error span
        ~label:(Format.asprintf "marked as `%s`" mark)
        ~notes:(header_says forbidden)
        (Format.asprintf "cannot use `%s`, which its C header marks as `%s`"
           name mark)
  | Macro_with_forbidden { macro; uses = { name; mark; _ } as uses } ->
      let marked =
        Format.asprintf "the C header marks `%s` as `%s`" name (mark_text mark)
      in
      Diagnostic.error span
        ~label:(Format.asprintf "uses `%s`" name)
        ~notes:(Diagnostic.Note marked :: header_says uses)
        (Format.asprintf "cannot use `%s`, a macro that uses `%s`" macro name)

let no_module name span =
  Diagnostic.error span ~label:"not found in this scope"
    (Format.asprintf "cannot find module `%s` in this scope" name)

let no_module_type name span =
  Diagnostic.error span ~label:"not found in this scope"
    (Format.asprintf "cannot find module type `%s` in this scope" name)

let no_module_type_in name span ~module_name =
  Diagnostic.error span
    ~label:(Format.asprintf "not found in `%s`" module_name)
    (Format.asprintf "cannot find module type `%s` in module `%s`" name
       module_name)

let no_type_to_define name span =
  Diagnostic.error span ~label:"not found in this module type"
    (Format.asprintf "cannot find type `%s` in this module type" name)

let asked_by_text = function
  | Given_module_type -> "the module type"
  | Functor_in_interface | Module_in_interface -> "the interface"
  | Functor_in_module_type | Module_in_module_type ->
      "the module type of the module around it"

let pp_asked_by ppf asked_by =
  Format.pp_print_string ppf (asked_by_text asked_by)

let kind_not_as_asked ~asked_by name span ~wanted ~found =
  Diagnostic.error span
    ~label:(Format.asprintf "`%s` is %a here" name pp_kind found)
    (Format.asprintf "`%s` is %a in %a" name pp_kind wanted pp_asked_by asked_by)

let not_the_same ?(notes = []) ~asked_by ~what name span =
  Diagnostic.error span ~label:"has another one"
    ~notes:(List.map (fun note -> Diagnostic.Note note) notes)
    (Format.asprintf "%s `%s` is not the one in %a" what name pp_asked_by
       asked_by)

let module_not_the_same ~asked_by name span =
  not_the_same ~asked_by ~what:"module" name span

let functor_not_the_same ~asked_by name span =
  not_the_same ~asked_by ~what:"functor" name span

let alias_is_own_in_parameter ~asked_by name span =
  not_the_same ~asked_by ~what:"module" name span
    ~notes:
      [
        "in a functor parameter, an alias in the module type is a module of \
         its own";
      ]

type difference =
  | Not_in_module of string
  | Only_in_module of string
  | Kind of { name : string; wanted : entity_kind; found : entity_kind }
  | Abstract_in_one of string
  | Another_module of string
  | Number_of_parameters of { name : string; wanted : int; found : int }

(* The difference is in the module type [outer], so it is named from there. *)
let inside_module_type outer =
  let inside name = outer ^ "::" ^ name in
  function
  | Not_in_module name -> Not_in_module (inside name)
  | Only_in_module name -> Only_in_module (inside name)
  | Kind { name; wanted; found } -> Kind { name = inside name; wanted; found }
  | Abstract_in_one name -> Abstract_in_one (inside name)
  | Another_module name -> Another_module (inside name)
  | Number_of_parameters { name; wanted; found } ->
      Number_of_parameters { name = inside name; wanted; found }

let count_of_parameters n =
  Format.asprintf "%d %s" n (if n = 1 then "parameter" else "parameters")

(* What two module types that change places differ in. *)
let seen_from_the_other = function
  | Not_in_module name -> Only_in_module name
  | Only_in_module name -> Not_in_module name
  | Kind { name; wanted; found } ->
      Kind { name; wanted = found; found = wanted }
  | Number_of_parameters { name; wanted; found } ->
      Number_of_parameters { name; wanted = found; found = wanted }
  | (Abstract_in_one _ | Another_module _) as either -> either

let parameter_asks_for_more ~declared_in name difference span =
  let note =
    match difference with
    | Not_in_module name ->
        Format.asprintf "`%s` is not in %a" name pp_asked_by declared_in
    | Only_in_module name ->
        Format.asprintf "`%s` is only in %a" name pp_asked_by declared_in
    | Kind { name; wanted; found } ->
        Format.asprintf "`%s` is %a in %a, and %a here" name pp_kind found
          pp_asked_by declared_in pp_kind wanted
    | Abstract_in_one name ->
        Format.asprintf "the type `%s` is abstract in only one of them" name
    | Another_module name ->
        Format.asprintf "the module `%s` is not the same in both" name
    | Number_of_parameters { name; wanted; found } ->
        Format.asprintf "the functor `%s` has %s in %a, and %d here" name
          (count_of_parameters found)
          pp_asked_by declared_in wanted
  in
  Diagnostic.error span ~label:"not every argument has this"
    ~notes:[ Note note ]
    (Format.asprintf
       "parameter `%s` asks for something that %a does not declare" name
       pp_asked_by declared_in)

let wrong_number_of_parameters ~declared_in name span ~declared ~found =
  Diagnostic.error span
    ~label:
      (Format.asprintf "expected %s, found %d"
         (count_of_parameters declared)
         found)
    (Format.asprintf "functor `%s` has %s but its declaration in %a has %d" name
       (count_of_parameters found)
       pp_asked_by declared_in declared)

let module_type_not_the_same ~asked_by name difference span =
  let note =
    match difference with
    | Not_in_module name ->
        Format.asprintf "`%s` is not in the one of the module" name
    | Only_in_module name ->
        Format.asprintf "`%s` is only in the one of the module" name
    | Kind { name; wanted; found } ->
        Format.asprintf "`%s` is %a in %a, and %a in the module" name pp_kind
          wanted pp_asked_by asked_by pp_kind found
    | Abstract_in_one name ->
        Format.asprintf "the type `%s` is abstract in only one of them" name
    | Another_module name ->
        Format.asprintf "the module `%s` is not the same in both" name
    | Number_of_parameters { name; wanted; found } ->
        Format.asprintf
          "the functor `%s` has %s in the module type, and %d in the module"
          name
          (count_of_parameters wanted)
          found
  in
  not_the_same ~notes:[ note ] ~asked_by ~what:"module type" name span

let is_defined_as_itself ~what name span =
  Diagnostic.error span
    ~label:(Format.asprintf "leads back to the %s being defined" what)
    (Format.asprintf "%s `%s` is defined as itself" what name)

let defined_as_itself = is_defined_as_itself ~what:"module"
let functor_defined_as_itself = is_defined_as_itself ~what:"functor"

let functor_not_applied name span =
  Diagnostic.error span ~label:"functor, not a module"
    ~notes:
      [
        Note
          (Format.asprintf
             "`%s` makes a module when it is applied to its arguments" name);
      ]
    (Format.asprintf "expected a module, found the functor `%s`" name)

let defined_as_module name span =
  Diagnostic.error span ~label:"not a functor"
    ~notes:[ Note "the module's interface declares it as a functor" ]
    (Format.asprintf "expected a functor, found the module `%s`" name)

let module_not_functor name span =
  Diagnostic.error span ~label:"not a functor"
    ~notes:[ Note "the module type declares it as a functor" ]
    (Format.asprintf "expected a functor, found the module `%s`" name)

let applied_to_module name span =
  Diagnostic.error span ~label:"not a functor"
    (Format.asprintf "expected a functor, found the module `%s`" name)

let wrong_number_of_arguments name span ~wanted ~found =
  let count = function
    | 1 -> "1 argument"
    | n -> Format.asprintf "%d arguments" n
  in
  let supplied = if found = 1 then "was" else "were" in
  Diagnostic.error span
    ~label:(Format.asprintf "expected %s, found %d" (count wanted) found)
    (Format.asprintf "functor `%s` takes %s but %s %s supplied" name
       (count wanted) (count found) supplied)

let applied_in ~place ~name span =
  Diagnostic.error span ~label:"makes a module with code of its own"
    ~notes:
      [
        Help
          (Format.asprintf
             "declare the module by its module type, `module %s : S;`, and \
              apply the functor where it is defined"
             name);
      ]
    (Format.asprintf "functor application in %s" place)

let not_all_declared ~asked_by names span =
  let names = List.map (Format.asprintf "`%s`") names in
  Diagnostic.error span
    ~label:(Format.asprintf "missing %s" (String.concat ", " names))
    (match asked_by with
    | Given_module_type ->
        "module does not have everything that its module type declares"
    | Functor_in_interface | Functor_in_module_type ->
        Format.asprintf "functor does not have everything that %a declares"
          pp_asked_by asked_by
    | Module_in_interface | Module_in_module_type ->
        Format.asprintf "module type does not have everything that %a declares"
          pp_asked_by asked_by)

let sees_only_what_is_above : Diagnostic.note =
  Note
    "the path of a module or a module type in a declaration sees only what is \
     above it"

let used_before_defined name span ~of_ ~defined =
  let is_itself = String.equal name of_ in
  Diagnostic.error span
    ~label:
      (if is_itself then "used before its definition"
       else Format.asprintf "used before the definition of `%s`" of_)
    ~related:[ (defined, Format.asprintf "`%s` defined here" of_) ]
    ~notes:
      [
        sees_only_what_is_above;
        Help (Format.asprintf "move the definition of `%s` above this" of_);
      ]
    (if is_itself then Format.asprintf "`%s` is used before it is defined" name
     else Format.asprintf "`%s` is used before `%s` is defined" name of_)

let no_module_in name span ~module_name =
  Diagnostic.error span
    ~label:(Format.asprintf "not found in `%s`" module_name)
    (Format.asprintf "cannot find module `%s` in module `%s`" name module_name)

let pp_tag_kind ppf : Ast.tag_kind -> unit = function
  | Tag_struct -> Format.pp_print_string ppf "struct"
  | Tag_union -> Format.pp_print_string ppf "union"
  | Tag_enum -> Format.pp_print_string ppf "enum"

(* A typedef can have the name that was meant for a tag. *)
let no_tag kind name span ~module_name ~is_name =
  let notes : Diagnostic.note list =
    if is_name then
      [
        Help
          (Format.asprintf "write the name `%s::%s` without `%a`" module_name
             name pp_tag_kind kind);
      ]
    else []
  in
  Diagnostic.error span
    ~label:(Format.asprintf "not found in `%s`" module_name)
    ~notes
    (Format.asprintf "cannot find `%a %s` in module `%s`" pp_tag_kind kind name
       module_name)

let tag_kind_differs name span ~written ~declared =
  Diagnostic.error span
    ~label:
      (Format.asprintf "expected `%a`, found `%a`" pp_tag_kind declared
         pp_tag_kind written)
    (Format.asprintf "`%s` is declared with `%a` in its header" name pp_tag_kind
       declared)

let ambiguous name span a b =
  Diagnostic.error span ~label:"ambiguous name"
    ~notes:
      [
        Note (Format.asprintf "it is in both `%s` and `%s`" a b);
        Help
          (Format.asprintf "write its path, or choose one with `using %s::%s;`"
             a name);
      ]
    (Format.asprintf "`%s` is ambiguous" name)

let tag_in_using name span ~module_name kind =
  Diagnostic.error span ~label:"not a name"
    ~notes:
      [
        Help
          (Format.asprintf "write the tag with its path: `%a %s::%s`"
             pp_tag_kind kind module_name name);
      ]
    "cannot bring a tag into scope with `using`"

let alias_of_parameter ~name ~parameter ~types ~type_inside span =
  let given ty = Format.asprintf "%s = %s::%s" ty parameter ty in
  let refinement =
    match types with
    | [] -> ""
    | _ :: _ ->
        Format.asprintf "<%s>" (String.concat ", " (List.map given types))
  in
  let help =
    match type_inside with
    | None ->
        Format.asprintf
          "write `module %s : S%s;`, where `S` is the module type of `%s`" name
          refinement parameter
    | Some inside ->
        Format.asprintf
          "give `%s` a module type whose types are those of `%s`, such as \
           `%s::%s`"
          name parameter parameter inside
  in
  Diagnostic.error span ~label:"another module in each application"
    ~notes:[ Help help ] "cannot alias a functor parameter in a module type"
