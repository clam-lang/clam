open Ast
module Node = Cst.Node
module Diagnostic = Source.Diagnostic

type name =
  | Deprecated
  | Nodiscard
  | Noreturn
  | Maybe_unused
  | Unsequenced
  | Reproducible
  | Fallthrough

type found =
  | Standard of name
  | Export  (** `[[export("name")]]`, which is not one of C23 *)
  | Unknown of string  (** as it is written, with its prefix *)

let spelling = function
  | Deprecated -> "deprecated"
  | Nodiscard -> "nodiscard"
  | Noreturn -> "noreturn"
  | Maybe_unused -> "maybe_unused"
  | Unsequenced -> "unsequenced"
  | Reproducible -> "reproducible"
  | Fallthrough -> "fallthrough"

(* C23 has each name with `__` around it too. *)
let standard = function
  | "deprecated" | "__deprecated__" -> Some Deprecated
  | "nodiscard" | "__nodiscard__" -> Some Nodiscard
  | "noreturn" | "__noreturn__" | "_Noreturn" | "___Noreturn__" -> Some Noreturn
  | "maybe_unused" | "__maybe_unused__" -> Some Maybe_unused
  | "unsequenced" | "__unsequenced__" -> Some Unsequenced
  | "reproducible" | "__reproducible__" -> Some Reproducible
  | "fallthrough" | "__fallthrough__" -> Some Fallthrough
  | _ -> None

(* [None] for one without a name, which the parser has reported. *)
let found attr =
  match (Attr.prefix attr, Attr.name attr) with
  | _, None -> None
  | Some prefix, Some name ->
      Some (Unknown (Format.asprintf "%s::%s" (text prefix) (text name)))
  | None, Some name -> (
      let name = text name in
      match standard name with
      | Some name -> Some (Standard name)
      | None when String.equal name "export" -> Some Export
      | None -> Some (Unknown name))

let attrs_of specs = List.concat_map Attr_spec.attrs specs

(* Where an attribute is *)

type place =
  | Own_type  (** [type T = struct { int x; };] and the abstract `type T;` *)
  | Type_name  (** `type T = int;`, another name for a type *)
  | Variable
  | Parameter
  | Function
  | Member
  | Enumerator
  | Module
  | Module_type
  | Label  (** [outer: loop { }] *)
  | After_parameters  (** `int f(int n) [[unsequenced]];` *)
  | Alone_in_function  (** [[[fallthrough]];] *)
  | Elsewhere of string  (** what it is on, where no attribute means anything *)

let describe_place = function
  | Own_type -> "a type"
  | Type_name -> "another name for a type"
  | Variable -> "a variable"
  | Parameter -> "a parameter"
  | Function -> "a function"
  | Member -> "a member"
  | Enumerator -> "an enumerator"
  | Module -> "a module"
  | Module_type -> "a module type"
  | Label -> "a label"
  | After_parameters -> "the type of a function"
  | Alone_in_function -> "no declaration"
  | Elsewhere what -> what

(* `type T = struct { int x; }*;` is a name for a pointer, and not for a type of
   its own. *)
let is_own_type ty =
  match Type.structure ty with
  | Some (Ty_specifier (Spec_struct _ | Spec_enum _ | Spec_enum_union _)) | None
    ->
      true
  | Some
      ( Ty_specifier
          ( Spec_basic _ | Spec_name _ | Spec_tag _ | Spec_typeof _
          | Spec_error _ )
      | Ty_qualified _ | Ty_pointer _ | Ty_optional _ | Ty_array _ | Ty_slice _
      | Ty_function _ ) ->
      false

let place_of_type decl =
  match Type_def.ty decl with
  | Some ty when not (is_own_type ty) -> Type_name
  | Some _ | None -> Own_type

let place_of_decl ~in_function = function
  | Decl_type decl -> place_of_type decl
  | Decl_var _ -> Variable
  | Decl_fn _ -> Function
  | Decl_module _ -> Module
  | Decl_module_type _ -> Module_type
  | Decl_attr _ ->
      if in_function then Alone_in_function else Elsewhere "no declaration"
  | Decl_using _ -> Elsewhere "a `using`"
  | Decl_static_assert _ -> Elsewhere "a `static_assert`"
  | Decl_macro _ -> Elsewhere "a macro"
  | Decl_error _ -> Elsewhere "no declaration"

let place_of ~in_function node =
  match Node.kind node with
  | Param -> Parameter
  | Member -> Member
  | Enumerator -> Enumerator
  | LabeledStmt -> Label
  | CaseLabel -> Elsewhere "a label of a `switch`"
  | ParamList | FnSuffix -> After_parameters
  | _ -> (
      match decl node with
      | Some decl -> place_of_decl ~in_function decl
      | None -> Elsewhere "a statement")

let is_declaration_of_name = function
  | Own_type | Type_name | Variable | Parameter | Function | Member | Enumerator
  | Module | Module_type ->
      true
  | Label | After_parameters | Alone_in_function | Elsewhere _ -> false

let fits name place =
  match name with
  | Deprecated -> is_declaration_of_name place
  | Maybe_unused -> is_declaration_of_name place || place = Label
  | Nodiscard -> place = Function || place = Own_type
  | Noreturn -> place = Function
  | Unsequenced | Reproducible -> place = After_parameters
  | Fallthrough -> place = Alone_in_function

(* What is wrong *)

let on place = Format.asprintf "on %s" (describe_place place)

let misplaced name span ~label ~notes =
  Diagnostic.error span ~label ~notes
    (Format.asprintf "misplaced `%s` attribute" (spelling name))

let where name place : Diagnostic.note =
  match (name, place) with
  | (Unsequenced | Reproducible), Function ->
      Help
        (Format.asprintf
           "write it after the parameters, as in `int f(int n) [[%s]];`"
           (spelling name))
  | (Deprecated | Nodiscard | Noreturn | Maybe_unused), After_parameters ->
      Help "write it before the declaration"
  | Nodiscard, _ ->
      Note
        "it is for a function, or for a type of its own, such as a struct or \
         an enum"
  | Noreturn, _ -> Note "it is for a function"
  | Deprecated, _ -> Note "it is for a declaration of a name"
  | Maybe_unused, _ -> Note "it is for a declaration of a name, or for a label"
  | (Unsequenced | Reproducible), _ ->
      Note "it is for the type of a function, after the parameters"
  | Fallthrough, _ ->
      Note "it is for a statement of its own, before the next `case`"

let misplaced_fallthrough =
  misplaced Fallthrough ~notes:[]
    ~label:"not the last statement before another case"

let unknown name span =
  Diagnostic.error span ~label:"not an attribute of C23"
    (Format.asprintf "cannot find attribute `%s`" name)

let duplicate name span ~earlier =
  Diagnostic.warning span ~label:"written again here"
    ~related:[ (earlier, "first written here") ]
    (Format.asprintf "duplicate `%s` attribute" (spelling name))

let without_arguments name span =
  Diagnostic.error span ~label:"unexpected arguments"
    (Format.asprintf "`%s` takes no arguments" (spelling name))

let not_a_text name span =
  Diagnostic.error span ~label:"expected a string literal"
    ~notes:
      [
        Help
          (Format.asprintf "write `[[%s(\"text\")]]`, or `[[%s]]` alone"
             (spelling name) (spelling name));
      ]
    (Format.asprintf "invalid argument of `%s`" (spelling name))

(* What the arguments say *)

type argument =
  | No_argument
  | Text of string
  | Not_a_text
  | Malformed_text of Source.Span.t * Text.error

(* As in C, strings beside each other are one. *)
let text_of_strings tokens =
  let rec go texts : Token.t list -> argument = function
    | [] -> Text (String.concat "" (List.rev texts))
    | { kind = String { prefix = Plain; text }; span; _ } :: rest -> (
        match Text.units Bits8 text with
        | Ok units ->
            let text =
              units |> List.to_seq |> Seq.map Char.chr |> String.of_seq
            in
            go (text :: texts) rest
        | Error error -> Malformed_text (span, error))
    | _ :: _ -> Not_a_text
  in
  match tokens with [] -> Not_a_text | _ :: _ -> go [] tokens

let argument attr =
  Attr.arguments attr |> Option.fold ~none:No_argument ~some:text_of_strings

let check_arguments name attr span =
  match (name, argument attr) with
  | _, No_argument | (Deprecated | Nodiscard), Text _ -> []
  | (Deprecated | Nodiscard), Not_a_text -> [ not_a_text name span ]
  | (Deprecated | Nodiscard), Malformed_text (span, error) ->
      [ Text.malformed span error ]
  | ( (Noreturn | Maybe_unused | Unsequenced | Reproducible | Fallthrough),
      (Text _ | Not_a_text | Malformed_text _) ) ->
      [ without_arguments name span ]

(* The attributes of one declaration *)

let check_at place specs =
  let check_standard ~earlier name attr span =
    if not (fits name place) then
      [ misplaced name span ~label:(on place) ~notes:[ where name place ] ]
    else
      let again =
        List.find_map
          (fun (other, earlier) -> if other = name then Some earlier else None)
          earlier
        |> Option.map (fun earlier -> duplicate name span ~earlier)
        |> Option.to_list
      in
      again @ check_arguments name attr span
  in
  let check_attr (earlier, reported) attr =
    match (found attr, span attr) with
    | None, _ | _, None -> (earlier, reported)
    | Some (Standard name), Some span ->
        let is_first =
          not (List.exists (fun (other, _) -> other = name) earlier)
        in
        ( (if is_first then (name, span) :: earlier else earlier),
          check_standard ~earlier name attr span :: reported )
    | Some Export, Some span ->
        ( earlier,
          [ Diagnostic.not_implemented span "the attribute `export` is" ]
          :: reported )
    | Some (Unknown name), Some span ->
        (earlier, [ unknown name span ] :: reported)
  in
  let _, reported = attrs_of specs |> List.fold_left check_attr ([], []) in
  List.rev reported |> List.concat

(* What a phase asks for *)

let has name specs =
  attrs_of specs
  |> List.exists (fun attr ->
      match found attr with
      | Some (Standard other) -> other = name
      | Some (Export | Unknown _) | None -> false)

let is_noreturn = has Noreturn

type mark = { text : string option }

(* One whose argument is no text has been reported. *)
let mark name specs =
  attrs_of specs
  |> List.find_map (fun attr ->
      match (found attr, argument attr) with
      | Some (Standard other), Text text when other = name ->
          Some { text = Some text }
      | Some (Standard other), (No_argument | Not_a_text | Malformed_text _)
        when other = name ->
          Some { text = None }
      | (Some (Standard _ | Export | Unknown _) | None), _ -> None)

let nodiscard = mark Nodiscard
let deprecated = mark Deprecated

type checked = { diagnostics : Diagnostic.t list; has_deprecated : bool }

let check file =
  let rec go ~in_function (reported, has_deprecated) node =
    let found =
      match (Node.kind node, attributes_in node) with
      (* The parser has reported where these are. *)
      | ErrorTree, _ | _, [] -> (reported, has_deprecated)
      | _, specs ->
          ( check_at (place_of ~in_function node) specs :: reported,
            has_deprecated || has Deprecated specs )
    in
    let in_function = in_function || Node.kind node = FnDecl in
    Node.child_nodes node |> List.fold_left (go ~in_function) found
  in
  let reported, has_deprecated =
    go ~in_function:false ([], false) (syntax file)
  in
  { diagnostics = List.concat (List.rev reported); has_deprecated }

type first = In_this_file | In_the_interface

let added_later name span ~attribute ~first =
  let notes =
    match first with
    | In_this_file -> []
    | In_the_interface ->
        [ Diagnostic.Note "the first declaration is in the `.clmi`" ]
  in
  Diagnostic.error span
    ~label:(Format.asprintf "the first declaration is not `%s`" attribute)
    ~notes:(notes @ [ Help "write it on the first declaration" ])
    (Format.asprintf "`%s` redeclared with a new `%s` attribute" name attribute)

type statement = Fallthrough of Source.Span.t | Nothing

let statement decl =
  attrs_of (Attr_decl.attributes decl)
  |> List.find_map (fun attr ->
      match found attr with
      | Some (Standard Fallthrough) -> span attr
      | Some (Standard _ | Export | Unknown _) | None -> None)
  |> Option.fold ~none:Nothing ~some:(fun span : statement -> Fallthrough span)
