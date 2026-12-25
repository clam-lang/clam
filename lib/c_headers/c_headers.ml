module Body_id = Symbol.Body_id
module Structs = Body_id.Map

(* What makes a declaration the same one in two imports. A typedef, a constant
   and an enumerator are no more than what they stand for, so two that differ
   are two. *)
module Key = struct
  type t =
    | Linked of string  (** a function or a variable *)
    | Typedef of { name : string; written : string }
    | Constant of { name : string; ty : string; value : string }
    | Tag of string
    | Untagged of { file : string option; offset : int; name : string option }
        (** The name is what a typedef gives it. A macro can declare several in
            one place. *)
    | Inside of { parent : t; index : int }
        (** of the types with no tag that a struct or a union declares *)

  let compare = Stdlib.compare
end

module Keys = Map.Make (Key)

type t = { mutable indexes : int Keys.t; mutable interface : Interface.t }

let create () = { indexes = Keys.empty; interface = Interface.empty }
let types t = t.interface

(* One import *)

type import = {
  shared : t;
  mutable structs : Body_id.t list;  (** the ones this import has given *)
  mutable conflicts : string list;  (** the last one first *)
}

let index import key =
  let shared = import.shared in
  match Keys.find_opt key shared.indexes with
  | Some index -> index
  | None ->
      let index = Keys.cardinal shared.indexes in
      shared.indexes <- Keys.add key index shared.indexes;
      index

let symbol import key name =
  Symbol.make Symbol.Module_id.c ~index:(index import key) name

let conflict import name =
  let message =
    Format.asprintf "`%s` is not declared as it is by headers included before"
      name
  in
  import.conflicts <- message :: import.conflicts

(* Types *)

(* Where a type is. A struct is needed in full only for its value, and not for
   what a pointer to a function takes. *)
type position = Value | Pointee | Result

let round_up n ~multiple = (n + multiple - 1) / multiple * multiple

(* Its members with a name and the anonymous ones. *)
let fields_of cursor =
  Clang.children cursor
  |> List.filter (fun child ->
      Clang.kind child = Clang.Field || Clang.is_anonymous_member child)

let rec first_name field =
  match Clang.name field with
  | _ when Clang.is_anonymous_member field ->
      List.find_map first_name (fields_of field)
  | "" -> None
  | name -> Some name

(* C has no offset of an anonymous member, but it has those of its members. *)
let offset_in whole field =
  if Clang.is_anonymous_member field then
    first_name field
    |> Option.map (fun name ->
        Clang.member_offset whole name
        - Clang.member_offset (Clang.type_ field) name)
  else Some (Clang.offset field)

(* Whether C puts the fields where it would with nothing said about it, by an
   attribute, a pragma or a member that is not among the fields. *)
let alignment_in ~packing ty =
  let own = Clang.alignment ty in
  Option.fold ~none:own ~some:(Int.min own) packing

let has_layout cursor fields ~packing =
  let whole = Clang.type_ cursor in
  let is_union = Clang.kind cursor = Union in
  let alignment_of ty = 8 * alignment_in ~packing ty in
  (* In bits, as [stop] is. *)
  let place (stop, alignment, agrees) field =
    let ty = Clang.type_ field in
    let own = alignment_of ty in
    let size = 8 * Clang.size ty in
    let aligned = round_up stop ~multiple:own in
    let crosses width = stop / size <> (stop + width - 1) / size in
    let start, width =
      match (Clang.bit_width field, packing) with
      | None, _ when is_union -> (0, size)
      | Some width, _ when is_union -> (0, width)
      | None, _ -> (aligned, size)
      | Some 0, _ -> (aligned, 0)
      (* One that would cross into another unit of its type starts there, but
         not when it is packed. *)
      | Some width, None when crosses width -> (aligned, width)
      | Some width, _ -> (stop, width)
    in
    let is_padding =
      Option.is_some (Clang.bit_width field)
      && String.equal (Clang.name field) ""
    in
    ( Int.max stop (start + width),
      (if is_padding then alignment else Int.max alignment own),
      agrees && offset_in whole field = Some start )
  in
  let stop, alignment, agrees = List.fold ~init:(0, 8, true) place fields in
  agrees
  && 8 * Clang.alignment whole = alignment
  && 8 * Clang.size whole = round_up stop ~multiple:alignment

(* The packing that puts each member where C does, if one does. *)
let packing_of cursor fields =
  [ None; Some 1; Some 2; Some 4; Some 8 ]
  |> List.find_opt (fun packing -> has_layout cursor fields ~packing)

let enumerators_of enum =
  Clang.children enum
  |> List.filter (fun child -> Clang.kind child = Clang.Enumerator)

(* An enum of C's is an integer, and so are its enumerators. As in C23 that is
   `int` if it has every value, though clang has an enum with no negative one be
   unsigned. One with a size of its own keeps its type. *)
let integer_of_enum cursor =
  let enum = Clang.definition cursor |> Option.value ~default:cursor in
  let fits_int child =
    Clang.enumerator_value ~enum child |> Integer.fits Integer.int
  in
  match (Clang.shape (Clang.enum_type enum), enumerators_of enum) with
  | _, [] -> None
  | Integer (Ranked (Int, _)), enumerators
    when List.for_all fits_int enumerators ->
      Some Integer.int
  | Integer ty, _ :: _ -> Some ty
  | _ -> None

type members = { fields : Clang.cursor list; packing : int option }

(* What of a type is not implemented, as C writes it. *)
let rec unsupported position ty =
  let this = Some (Clang.text ty) in
  if Clang.is_volatile ty then this
  else
    match (Clang.shape ty, position) with
    | (Bool | Integer _ | Floating _), _ -> None
    | Void, (Pointee | Result) -> None
    | Void, Value -> this
    | Pointer pointee, _ -> unsupported Pointee pointee
    | Record _, Pointee -> None
    | Record cursor, (Value | Result) ->
        if Option.is_some (complete cursor) then None else this
    | Array { length; element }, _ ->
        if length > 0 then unsupported Value element else this
    | Function_type, Pointee ->
        unsupported_in_signature ~result:Pointee ~parameter:Pointee ty
    | Function_type, (Value | Result) -> this
    | Enumeration cursor, _ ->
        if Option.is_some (integer_of_enum cursor) then None else this
    | (Unsized_array _ | Invalid | Unknown_shape), _ -> this

and unsupported_in_signature ~result:position ~parameter ty =
  let { Clang.result; params; is_variadic = _ } = Clang.signature ty in
  match unsupported position result with
  | Some _ as text -> text
  | None -> List.find_map (unsupported_parameter parameter) params

(* An array or a function there is a pointer to it. *)
and unsupported_parameter position ty =
  match Clang.shape ty with
  | (Array _ | Unsized_array _) when Clang.is_volatile ty ->
      Some (Clang.text ty)
  | Array { element; _ } | Unsized_array element -> unsupported Pointee element
  | Function_type -> unsupported Pointee ty
  | Void | Bool | Integer _ | Floating _ | Pointer _ | Record _ | Enumeration _
  | Invalid | Unknown_shape ->
      unsupported position ty

(* The fields of a struct or a union and its packing, if it can be used in
   full. *)
and complete cursor =
  match Clang.definition cursor with
  | Some cursor when List.mem (Clang.kind cursor) [ Clang.Struct; Union ] -> (
      let is_plain field =
        (Option.is_some (Clang.bit_width field)
        || Clang.is_anonymous_member field
        || not (String.equal (Clang.name field) ""))
        && Option.is_none (unsupported Value (Clang.type_ field))
      in
      match fields_of cursor with
      | _ :: _ as fields when List.for_all is_plain fields ->
          packing_of cursor fields
          |> Option.map (fun packing -> { fields; packing })
      | _ -> None)
  | Some _ | None -> None

(* As C writes it: `struct s`, or the name that a typedef gives one with no
   tag. *)
let written_name cursor =
  if Clang.is_anonymous cursor then None
  else Some (Clang.text (Clang.type_ cursor))

let has_tag cursor =
  written_name cursor |> Option.exists (fun name -> String.contains name ' ')

let rec record_key cursor : Key.t =
  let parent = Clang.parent cursor in
  match Clang.kind parent with
  | _ when has_tag cursor -> Tag (Clang.name cursor)
  | Struct | Union ->
      let index =
        Clang.children parent
        |> List.find_index (Clang.equal cursor)
        |> Option.get
      in
      Inside { parent = record_key parent; index }
  | _ ->
      let { Clang.file; offset; _ } = Clang.place cursor in
      Untagged { file; offset; name = written_name cursor }

let same_bits (a : Ty.bits) (b : Ty.bits) =
  a.width = b.width && Ty.agrees a.laid_out_as b.laid_out_as

let same_fields (a : Ty.field list) (b : Ty.field list) =
  List.compare_lengths a b = 0
  && List.for_all2
       (fun (a : Ty.field) (b : Ty.field) ->
         Option.equal String.equal a.name b.name
         && Ty.slots_agree a.slot b.slot
         && Option.equal same_bits a.bits b.bits)
       a b

let same_members (a : Ty.members) (b : Ty.members) =
  Option.equal Int.equal a.packing b.packing && same_fields a.fields b.fields

let same_body (a : Ty.body) (b : Ty.body) =
  match (a, b) with
  | Members a, Members b | Alternatives a, Alternatives b -> same_members a b
  | Members _, Alternatives _ | Alternatives _, Members _ -> false
  | Cases _, _ | _, Cases _ -> failwith "an enum union of C's"

let add_body import id body =
  let interface = import.shared.interface in
  import.shared.interface <-
    { interface with structs = Structs.add id body interface.structs }

(* Of a type that is supported. *)
let rec slot import ty : Ty.slot =
  let constness : Ty.constness = if Clang.is_const ty then Const else Mutable in
  let unqualified : Ty.slot =
    match Clang.shape ty with
    | Void -> Ty.mutable_ Void
    | Bool -> Ty.mutable_ Bool
    | Integer integer -> Ty.mutable_ (Integer integer)
    | Floating floating -> Ty.mutable_ (Floating floating)
    | Pointer pointee ->
        let pointer : Ty.t = Pointer (slot import pointee) in
        Ty.mutable_ (if Clang.is_non_null ty then pointer else Optional pointer)
    | Record cursor -> Ty.mutable_ (record import cursor)
    | Array { element; length } -> Ty.array (slot import element) length
    | Function_type -> Ty.mutable_ (Function (signature import ty))
    | Enumeration cursor -> (
        match integer_of_enum cursor with
        | Some integer -> Ty.mutable_ (Integer integer)
        | None -> failwith "an enum with no enumerators")
    | Unsized_array _ | Invalid | Unknown_shape ->
        failwith "a C type that is not supported"
  in
  Ty.qualify constness unqualified

and signature import ty : Ty.signature =
  let { Clang.result; params; is_variadic } = Clang.signature ty in
  {
    params = List.map (parameter import) params;
    result = Ty.copied (slot import result).ty;
    is_variadic;
  }

and parameter import ty : Ty.t =
  match Clang.shape ty with
  | Array { element; _ } | Unsized_array element ->
      let constness : Ty.constness =
        if Clang.is_const ty then Const else Mutable
      in
      Optional (Pointer (Ty.qualify constness (slot import element)))
  | Function_type -> Optional (Pointer (slot import ty))
  | Void | Bool | Integer _ | Floating _ | Pointer _ | Record _ | Enumeration _
  | Invalid | Unknown_shape ->
      Ty.copied (slot import ty).ty

(* An enum keeps the sign that the C compiler gives it. *)
and laid_out_as ty : Ty.t =
  match Clang.shape ty with
  | Enumeration cursor -> (
      let enum = Clang.definition cursor |> Option.value ~default:cursor in
      match Clang.shape (Clang.enum_type enum) with
      | Integer integer -> Integer integer
      | _ -> failwith "an enum that is not an integer")
  | Bool -> Bool
  | Integer integer -> Integer integer
  | _ -> failwith "a bit-field of another type"

(* One that cannot be used in full has no body, unless another import gives it
   one. *)
and record import cursor : Ty.t =
  let definition = Clang.definition cursor |> Option.value ~default:cursor in
  let start = index import (record_key definition) in
  let name = written_name definition in
  let id = Body_id.make Symbol.Module_id.c Interface ~start ~name in
  complete cursor
  |> Option.iter (fun members ->
      if not (List.exists (Body_id.equal id) import.structs) then (
        import.structs <- id :: import.structs;
        define import id (Clang.kind definition) members));
  match Clang.kind definition with Union -> Union id | _ -> Struct id

(* The type is known before its fields are, which can point to it. *)
and define import id kind { fields; packing } =
  let field cursor : Ty.field =
    let ty = Clang.type_ cursor in
    {
      name =
        (match Clang.name cursor with
        | _ when Clang.is_anonymous_member cursor -> None
        | "" -> None
        | name -> Some name);
      slot = slot import (Clang.type_ cursor);
      bits =
        Clang.bit_width cursor
        |> Option.map (fun width : Ty.bits ->
            { width; laid_out_as = laid_out_as (Clang.type_ cursor) });
      is_unaligned = alignment_in ~packing ty < Clang.alignment ty;
    }
  in
  let fields = List.map field fields in
  let body : Ty.body =
    match kind with
    | Clang.Union -> Alternatives { fields; packing }
    | _ -> Members { fields; packing }
  in
  match Structs.find_opt id import.shared.interface.structs with
  | Some earlier when not (same_body earlier body) ->
      Body_id.name id
      |> Option.value ~default:"an unnamed type"
      |> conflict import
  | Some _ -> ()
  | None -> add_body import id body

(* Declarations *)

type entry = Modules.entity Modules.entry

let known kind symbol : entry = Known { symbol; kind; completeness = Complete }

let not_implemented name reason : entry =
  Not_implemented (Format.asprintf "`%s`, %s, is" name reason)

let uses_type name text =
  not_implemented name (Format.asprintf "which uses the C type `%s`" text)

let agree (a : Interface.kind) (b : Interface.kind) =
  match (a, b) with
  | Function a, Function b -> Ty.signatures_agree a b
  | Variable a, Variable b -> Ty.slots_agree a b
  | Constant _, Constant _ -> true
  | (Function _ | Variable _ | Constant _), _ -> false

let add_value import symbol kind =
  let interface = import.shared.interface in
  match Symbol.Map.find_opt symbol interface.values with
  | Some earlier when not (agree earlier.kind kind) ->
      conflict import (Symbol.name symbol)
  | Some _ -> ()
  | None ->
      let value : Interface.value = { kind; linkage = C_symbol } in
      let values = Symbol.Map.add symbol value interface.values in
      import.shared.interface <- { interface with values }

(* The name that the library has a symbol for can differ from C's. *)
let is_renamed cursor name =
  Clang.children cursor
  |> List.exists (fun child ->
      Clang.kind child = Asm_label
      && not (List.mem (Clang.name child) [ name; "_" ^ name ]))

let linked import cursor name kind ~unsupported ~convert : entry =
  match (Clang.linkage cursor, unsupported) with
  | Internal, _ ->
      not_implemented name "which its header defines instead of a library"
  | External, _ when is_renamed cursor name ->
      not_implemented name "which has another name in its library"
  | External, Some text -> uses_type name text
  | External, None ->
      let symbol = symbol import (Linked name) name in
      add_value import symbol (convert ());
      known kind symbol

let function_ import cursor name =
  let ty = Clang.type_ cursor in
  let unsupported =
    unsupported_in_signature ~result:Result ~parameter:Value ty
  in
  let convert () : Interface.kind = Function (signature import ty) in
  linked import cursor name Function ~unsupported ~convert

let variable import cursor name =
  let ty = Clang.type_ cursor in
  linked import cursor name Variable ~unsupported:(unsupported Value ty)
    ~convert:(fun () -> Variable (slot import ty))

let type_entry import name ty : entry =
  match unsupported Pointee ty with
  | Some text -> uses_type name text
  | None ->
      let slot = slot import ty in
      let written = Format.asprintf "%a" Ty.pp_slot slot in
      let symbol = symbol import (Typedef { name; written }) name in
      let interface = import.shared.interface in
      let types = Symbol.Map.add symbol slot interface.types in
      import.shared.interface <- { interface with types };
      known Type symbol

let typedef import cursor name =
  type_entry import name (Clang.underlying cursor)

let constant_key name : Interface.constant -> Key.t = function
  | Integer_constant { ty; value } ->
      let ty = Format.asprintf "%a" Integer.pp ty in
      Constant { name; ty; value = Z.to_string value }
  | Floating_constant { ty; value } ->
      let ty = Format.asprintf "%a" Floating.pp ty in
      Constant { name; ty; value = Format.asprintf "%h" value }
  | Enumerator _ -> failwith "an enumerator of C's with a type of its own"

let constant import name constant =
  let symbol = symbol import (constant_key name constant) name in
  add_value import symbol (Constant constant);
  known Constant symbol

let integer import name ty value =
  constant import name (Integer_constant { ty; value })

let enumerators import enum =
  let entry child =
    let name = Clang.name child in
    match integer_of_enum enum with
    | Some ty ->
        (name, integer import name ty (Clang.enumerator_value ~enum child))
    | None -> (name, uses_type name (Clang.text (Clang.type_ enum)))
  in
  enumerators_of enum |> List.map entry

(* C gives what is declared inside a struct the scope that the struct has. *)
let rec declaration import cursor =
  let name = Clang.name cursor in
  match Clang.kind cursor with
  | Function -> [ (name, function_ import cursor name) ]
  | Variable -> [ (name, variable import cursor name) ]
  | Typedef -> [ (name, typedef import cursor name) ]
  | Enum -> enumerators import cursor
  | Struct | Union ->
      Clang.children cursor |> List.concat_map (declaration import)
  | Enumerator | Field | Macro | Reference | Wrapper | Asm_label | Other -> []

(* Tags. The name of the entry is as C writes it, so that it is not a
   typedef's. *)

let tag import cursor kind : Modules.tag =
  let ty = Clang.type_ cursor in
  { kind; entry = type_entry import (Clang.text ty) ty }

let rec tags import cursor =
  let named kind =
    if has_tag cursor then [ (Clang.name cursor, tag import cursor kind) ]
    else []
  in
  let inside () = Clang.children cursor |> List.concat_map (tags import) in
  match Clang.kind cursor with
  | Struct -> named Tag_struct @ inside ()
  | Union -> named Tag_union @ inside ()
  | Enum -> named Tag_enum
  | Function | Variable | Typedef | Enumerator | Field | Macro | Reference
  | Wrapper | Asm_label | Other ->
      []

(* Macros *)

let macro_function = Format.asprintf "c6_macro_%d"

(* C finds what a macro stands for, as the initializer of a variable, each on a
   line of its own. One that is no expression is an error there. The variable is
   in a function, where its initializer need not be constant. *)
let macro_probe names =
  names
  |> List.mapi (fun i name ->
      Format.asprintf "void %s(void) { __auto_type value = (%s); }\n"
        (macro_function i) name)
  |> String.concat ""

let is_from_file cursor = Option.is_some (Clang.place cursor).file

let macro_names declarations =
  declarations
  |> List.filter (fun cursor ->
      Clang.kind cursor = Clang.Macro
      && is_from_file cursor
      && not (Clang.is_function_like cursor))
  |> List.map Clang.name
  |> List.sort_uniq String.compare

(* The declaration that an initializer is only the name of. *)
let rec names cursor =
  match (Clang.kind cursor, Clang.children cursor) with
  | Reference, _ -> Some (Clang.name (Clang.referenced cursor))
  | Wrapper, [ inner ] -> names inner
  | _ -> None

let macro import declared name probe =
  let ty = Clang.type_ probe in
  let alias =
    Clang.children probe |> List.find_map names
    |> Option.and_then (fun name -> List.assoc_opt name declared)
  in
  let value =
    match Clang.shape ty with
    | Integer ty ->
        Clang.integer_value probe |> Option.map (integer import name ty)
    | Floating ty ->
        Clang.floating_value probe
        |> Option.map (fun value ->
            constant import name (Floating_constant { ty; value }))
    | _ -> None
  in
  match (Clang.shape ty, alias, value) with
  | Invalid, _, _ -> None
  | _, Some entry, _ | _, None, Some entry -> Some (name, entry)
  | _, None, None ->
      Some (name, not_implemented name "a macro that is not a constant number")

(* The first variable that is declared in a function. *)
let rec variable_inside cursor =
  match Clang.kind cursor with
  | Variable -> Some cursor
  | _ -> List.find_map variable_inside (Clang.children cursor)

let macros import ~path declared names unit_ =
  let wrong_lines =
    Clang.errors unit_
    |> List.filter_map (fun ({ place; _ } : Clang.error) ->
        if place.file = Some path then Some place.line else None)
  in
  let probes =
    Clang.declarations unit_
    |> List.filter (fun cursor ->
        Clang.kind cursor = Clang.Function
        && not (List.mem (Clang.place cursor).line wrong_lines))
    |> List.map (fun cursor -> (Clang.name cursor, cursor))
    |> List.to_seq |> String.Map.of_seq
  in
  let probe i =
    String.Map.find_opt (macro_function i) probes
    |> Option.and_then variable_inside
  in
  names
  |> List.mapi (fun i name -> (name, probe i))
  |> List.filter_map (fun (name, probe) ->
      Option.bind probe (macro import declared name))

(* Files *)

let include_line name =
  if String.starts_with ~prefix:"<" name then
    Format.asprintf "#include %s\n" name
  else Format.asprintf "#include \"%s\"\n" name

let describe path ({ message; place } : Clang.error) =
  match place.file with
  | Some file when not (String.equal file path) ->
      Format.asprintf "%s:%d: %s" file place.line message
  | Some _ | None -> message

let parse ~search ~path text =
  let args =
    [ "-xc"; "-std=c23"; "-nostdinc"; "-ferror-limit=0"; "-w" ]
    @ List.concat_map (fun directory -> [ "-isystem"; directory ]) search
  in
  Clang.parse ~args ~path text

let declare import ~path ~parse text declarations =
  let declared =
    declarations |> List.filter is_from_file
    |> List.concat_map (declaration import)
  in
  let names = macro_names declarations in
  let macros =
    parse (text ^ macro_probe names)
    |> Option.fold ~none:[] ~some:(macros import ~path declared names)
  in
  let is_declared name = List.mem_assoc name declared in
  let replaces (name, (entry : entry)) =
    match entry with
    | Known _ -> true
    | Unknown | Not_implemented _ -> not (is_declared name)
  in
  declared @ List.filter replaces macros

let import shared ~search ~directory names =
  let path = Filename.concat directory "c6-headers.c" in
  let parse = parse ~search ~path in
  let text = names |> List.map include_line |> String.concat "" in
  match parse text with
  | None -> Error [ "clang could not read them" ]
  | Some unit_ -> (
      match Clang.errors unit_ with
      | _ :: _ as errors -> Error (List.map (describe path) errors)
      | [] -> (
          let import = { shared; structs = []; conflicts = [] } in
          let declarations = Clang.declarations unit_ in
          let entries = declare import ~path ~parse text declarations in
          let tags =
            declarations |> List.filter is_from_file
            |> List.concat_map (tags import)
          in
          match List.rev import.conflicts with
          | [] -> Ok (Modules.of_headers ~tags entries)
          | conflicts -> Error conflicts))
