type t = {
  names : string Clang.Table.t;
      (** of the structs and the enums with no name of their own *)
  searched : unit Clang.Table.t;
      (** the structs and the files whose declarations are all in [names] *)
}

let create () =
  { names = Clang.Table.create (); searched = Clang.Table.create () }

let own_name cursor =
  if Clang.is_anonymous cursor then None
  else Some (Clang.text (Clang.type_ cursor))

let some_value_of written = Format.asprintf "(*(%s*)0)" written

(* The struct behind a `va_list` is in no header, and no program can name it. It
   is the `va_list` itself on arm64, and an element of it on x86-64. *)
let of_builtin cursor =
  match ((Clang.place cursor).file, Clang.name cursor) with
  | None, "__va_list" -> Some "__builtin_va_list"
  | None, "__va_list_tag" ->
      Some (Format.asprintf "typeof(%s[0])" (some_value_of "__builtin_va_list"))
  | (Some _ | None), _ -> None

(* The struct or the enum with no name that the type [ty] leads to, and an
   expression for it, if [text] is one of the type [ty]. Nothing evaluates the expression:

     typedef struct { int w; }* Handle;

     Handle    ( *(Handle* )0)          a pointer, so this goes on with
     *Handle   ( *( *(Handle* )0))      the struct *)
let rec nameless_in ty text =
  match Clang.shape ty with
  | Record cursor | Enumeration cursor ->
      Clang.definition cursor
      |> Option.and_then (fun definition ->
          if Clang.is_anonymous definition then Some (definition, text)
          else None)
  | Pointer pointee -> nameless_in pointee (Format.asprintf "(*%s)" text)
  | Array { element; _ } | Unsized_array element ->
      nameless_in element (Format.asprintf "%s[0]" text)
  | Void | Bool | Integer _ | Floating _ | Function_type | Invalid
  | Unknown_shape ->
      None

(* The declaration can have a `const` that the struct has not: `static const
   struct { int n; } first;`. *)
let type_of = Format.asprintf "typeof_unqual(%s)"

let rec find t cursor =
  match (of_builtin cursor, own_name cursor) with
  | (Some _ as name), _ | None, (Some _ as name) -> name
  | None, None ->
      let scope = Clang.parent cursor in
      if not (Clang.Table.mem t.searched scope) then search t scope;
      Clang.Table.find_opt t.names cursor

(* All declarations of [scope] are looked at together and once, as it can have
   any number of types with no name. The first one that leads to a type counts. *)
and search t scope =
  Clang.Table.replace t.searched scope ();
  let value_of_scope = lazy (Option.map some_value_of (around t scope)) in
  let nameless_of declaration =
    let name = Clang.name declaration in
    match Clang.kind declaration with
    | Typedef -> nameless_in (Clang.underlying declaration) (some_value_of name)
    | Variable -> nameless_in (Clang.type_ declaration) name
    (* C has no `typeof` of a bit-field. *)
    | Field when Option.is_some (Clang.bit_width declaration) -> None
    | Field ->
        Lazy.force value_of_scope
        |> Option.and_then (fun value ->
            Format.asprintf "%s.%s" value name
            |> nameless_in (Clang.type_ declaration))
    | Function | Struct | Union | Enum | Enumerator | Macro | Reference
    | Type_reference | Wrapper | Asm_label | Must_be_used | String_literal
    | Compound_literal | Size | Other ->
        None
  in
  Clang.children scope
  |> List.filter_map nameless_of
  |> List.iter (fun (definition, text) ->
      if not (Clang.Table.mem t.names definition) then
        Clang.Table.replace t.names definition (type_of text))

(* The type that has the members of [cursor], also if that is an anonymous
   member. *)
and around t cursor =
  if Clang.is_anonymous_member cursor then around t (Clang.parent cursor)
  else find t cursor
