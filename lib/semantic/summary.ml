type t = { span : Source.Span.t; text : string }

let pp_params ppf ({ params; is_variadic; _ } : Ty.signature) =
  let params = Iarray.to_list params |> List.map (Format.asprintf "%a" Ty.pp) in
  Format.pp_print_string ppf
    (String.concat ", " (params @ if is_variadic then [ "..." ] else []))

(* Each of the functions here gives a line of Clam, as `int EXIT_FAILURE =
   1`. *)

let constant name : Interface.constant -> string = function
  | Integer_constant { ty; value } ->
      Format.asprintf "%a %s = %a" Integer.pp ty name Z.pp_print value
  | Enumerator { enum; value } | Enum_constant { enum; value } ->
      Format.asprintf "%a %s = %a" Ty.pp (Enum enum) name Z.pp_print value
  | Floating_constant { ty; _ } ->
      Format.asprintf "%a %s" Ty.pp (Floating ty) name
  | Bool_constant value -> Format.asprintf "bool %s = %b" name value
  | C_string { element; _ } ->
      Format.asprintf "%a %s" Ty.pp (Interface.c_string element) name
  | Null -> Format.asprintf "%s = nullptr" name

let value name ({ kind; _ } : Interface.value) =
  match kind with
  | Function { signature; constexpr; returns; nodiscard; params = _ } ->
      let attributes =
        (match nodiscard with Some _ -> "[[nodiscard]] " | None -> "")
        ^ match returns with Never_returns -> "[[noreturn]] " | Returns -> ""
      and mark =
        match constexpr with Constexpr -> "constexpr " | Not_constexpr -> ""
      in
      Format.asprintf "%s%s%a %s(%a)" attributes mark Ty.pp signature.result
        name pp_params signature
  | Variable slot | Expression { slot; _ } ->
      Format.asprintf "%a %s" Ty.pp_slot slot name
  | Constant c -> constant name c

let member ({ name; slot; _ } : Ty.member) =
  Format.asprintf "    %a%s;" Ty.pp_slot slot
    (Option.fold ~none:"" ~some:(Format.asprintf " %s") name)

(* The body of [ty], which is a [keyword] with the id [id]. A C header can declare
   a struct and not say what is in it, as `typedef struct handle handle_t;`. That
   is only its name, `struct handle`. *)
let body keyword (types : Interface.t) ty id =
  if Ty.Body_id.Map.mem id types.structs then
    let members =
      Ty.members types.structs id
      |> List.map (fun (_, declared) -> member declared)
    in
    String.concat "\n" (((keyword ^ " {") :: members) @ [ "}" ])
  else Format.asprintf "%a" Ty.pp ty

(* An abstract type is only declared: `type Key;`. One that stands for an abstract
   type often has its name, so that one has its module too: `type Key =
   elem::Key;`. *)
let type_ types symbol name (slot : Ty.slot) =
  let defined definition = Format.asprintf "type %s = %s;" name definition in
  match slot.ty with
  | Abstract abstract when Symbol.equal abstract symbol ->
      Format.asprintf "type %s;" name
  | Abstract _ -> defined (Format.asprintf "%a" Ty.pp_qualified slot)
  | Struct id -> defined (body "struct" types slot.ty id)
  | Union id -> defined (body "union" types slot.ty id)
  | Enum_union id -> defined (body "enum union" types slot.ty id)
  | Enum { underlying; _ } ->
      defined (Format.asprintf "enum : %a" Integer.pp underlying)
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Array _ | Slice _ | Function _ | Error ->
      defined (Format.asprintf "%a" Ty.pp_slot slot)

(* [None] for a local type, whose meaning [Check] does not give, and for a
   constant with an error. *)
let symbol (analysis : Driver.analysis) symbol =
  let name = Token.spell_name (Symbol.name symbol) in
  let { Interface.values; types; _ } = analysis.types in
  match
    (Symbol.Map.find_opt symbol values, Symbol.Map.find_opt symbol types)
  with
  | Some v, _ -> Some (value name v)
  | None, Some slot -> Some (type_ analysis.types symbol name slot)
  | None, None -> (
      match
        ( Symbol.Map.find_opt symbol analysis.locals,
          Symbol.Map.find_opt symbol analysis.constants )
      with
      | Some slot, _ ->
          Some
            (Format.asprintf "%a %s" Ty.pp
               (Ty.drop_outer_restrict slot.ty)
               name)
      | None, Some value -> Some (constant name value)
      | None, None -> None)

(* A module is shown by its own name, so an alias shows what it stands for. One that
   a module type declares has none, as each module of that type has its own:

     module type Has { module inner : Any; }          module inner       *)
let module_named name module_ =
  match Modules.owner module_ with
  | Module_type -> Format.asprintf "module %s" name
  | In_file _ | Module _ | Parameter _ | Functor _ | Application _ ->
      Format.asprintf "module %a" Modules.pp_name module_

(* A member is shown as a variable of its type is: `int x`. *)
let member_named (analysis : Driver.analysis)
    ({ body_id; index } : Named.member) =
  if Ty.Body_id.Map.mem body_id analysis.structs then
    Ty.member_at analysis.structs body_id index
    |> Option.and_then (fun ({ name; slot; _ } : Ty.member) ->
        name
        |> Option.map (fun name -> Format.asprintf "%a %s" Ty.pp_slot slot name))
  else None

(* How the functor whose name is at [target] is declared, without its body:
   `module cell(elem : Ord)`. *)
let functor_header ({ span; written_in; _ } : Definition.target) =
  match written_in with
  | Clam file -> (
      let written span = Source.Span.text file.text span in
      let declaration =
        Cst.Node.token_at_offset span.start (Ast.syntax file.tree)
        |> Option.and_then (fun at ->
            List.find_map Ast.decl (Cst.Node.token_ancestors at))
      in
      match declaration with
      | Some (Decl_module decl) ->
          Ast.Module_decl.params decl
          |> Option.map (fun params ->
              List.filter_map Ast.span params
              |> List.map written |> String.concat ", "
              |> Format.asprintf "module %s(%s)" (written span))
      | Some
          ( Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _
          | Decl_macro _ | Decl_attr _ | Decl_module_type _ | Decl_using _
          | Decl_error _ )
      | None ->
          None)
  | C_header -> None

let of_referent workspace analysis : Named.referent -> string option = function
  | Symbol s -> symbol analysis s
  | Module { name; module_ } -> Some (module_named name module_)
  | Module_type { name; declares } ->
      Definition.of_referent Declaration workspace analysis
        (Module_type { name; declares })
      |> List.find_map (fun ({ written_in; span; _ } : Definition.target) ->
          match written_in with
          | Clam file ->
              Cst.Node.token_at_offset span.start (Ast.syntax file.tree)
              |> Option.and_then (fun (at : Cst.Node.token) ->
                  Token.name at.token)
          | C_header -> None)
      |> Option.map (Format.asprintf "module type %s")
  | Functor functor_ ->
      Definition.of_referent Declaration workspace analysis (Functor functor_)
      |> List.find_map functor_header
  | Member member -> member_named analysis member

let at workspace path offset =
  match Workspace.analysis workspace path with
  | Ok analysis -> (
      let names = Name.at analysis offset in
      let texts =
        List.filter_map
          (fun ({ referent; _ } : Name.t) ->
            of_referent workspace analysis referent)
          names
      in
      match (names, texts) with
      | { span; _ } :: _, _ :: _ ->
          Some { span; text = String.concat "\n" texts }
      | [], _ | _ :: _, [] -> None)
  | Error _ -> None
