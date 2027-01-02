module Body_id = Symbol.Body_id
module Structs = Body_id.Map
module C_key = Symbol.C_key

type places = { declared : C_include.place; defined : C_include.place option }

(* What one reading found on the disk. *)
type files_read = {
  included : Symbol.Header_id.t list;  (** by the import itself, in order *)
  all : Path.t list;
      (** with those that these include in turn, without symbolic links *)
}

module Header_lists = Map.Make (struct
  type t = Symbol.Header_id.t list

  let compare = List.compare Symbol.Header_id.compare
end)

module Entities = Map.Make (struct
  type t = C_include.entity

  let compare = Stdlib.compare
end)

type header_module = {
  headers : C_include.t;
  names : Modules.t;
  types : Interface.t;
  without_body : Body_id.Set.t;
  digest : Digest.t;
}

type imported = {
  headers : C_include.t;
      (** as the first import of these files wrote them, which the names of the
          module have as theirs *)
  result : (header_module, string list) result;
}

type struct_in_c = {
  written : string;
  defined_in : C_include.t list;
      (** the imports that say what is in it, the last one first *)
  enums : C_include.enum list;  (** in its members *)
}

type importer = Compiled_module | Other_module

(* Where an import is among all of the program: those of the module that is
   compiled come first, and [index] counts them as they are read. *)
type import_place = { importer : importer; index : int }

(* All that the readings of headers so far found. It changes only by reading
   headers, so one value of it is what a check knows after some readings, and
   [Header_cache] can give it back to the next check. *)
type readings = {
  interface : Interface.t;
      (** of all imports together, to find a name that one declares differently
          than an earlier one *)
  read_order : int Entities.t;
      (** of each entity that the C of a module can include, by when it was
          first read *)
  entities_read : int;
  files : Path.t list;
  places : places Symbol.Map.t;
  struct_headers : Symbol.Header_id.t Body_id.Map.t;
      (** the header that each struct with a body is defined in *)
  macros : String.Set.t;  (** those without parameters, of any import *)
  structs_in_c : struct_in_c Body_id.Map.t;
  imported : imported C_include.Map.t;
      (** for each list of headers, as they were written *)
  modules : (Path.t list * imported) Header_lists.t;
      (** for each list of files, with all that was read for it *)
  canonical : Path.t Path.Map.t;
      (** the path without symbolic links of each file that was looked at *)
}

module Cache = struct
  type t = readings Header_cache.t

  let create = Header_cache.create
end

type t = {
  mutable readings : readings;
  mutable position : readings Header_cache.position;
  mutable compiled_wrote : C_include.t C_include.Map.t;
      (** how the module that is compiled wrote the [headers] of an [imported]
      *)
  mutable imports_read : int;
  mutable import_places : import_place C_include.Map.t;
  project_root : Path.t;
}

let update shared change = shared.readings <- change shared.readings

type configuration = Header_parse.configuration = {
  include_paths : Path.t list;
  system_paths : Path.t list;
  defines : string list;
}

let with_unit = Header_parse.with_unit
let check_compatible = Header_conflicts.check

let create ?cache ~project_root () =
  {
    readings =
      {
        interface = Interface.empty;
        read_order = Entities.empty;
        entities_read = 0;
        files = [];
        places = Symbol.Map.empty;
        struct_headers = Body_id.Map.empty;
        macros = String.Set.empty;
        structs_in_c = Body_id.Map.empty;
        imported = C_include.Map.empty;
        modules = Header_lists.empty;
        canonical = Path.Map.empty;
      };
    position = Header_cache.start cache ~project_root;
    compiled_wrote = C_include.Map.empty;
    imports_read = 0;
    import_places = C_include.Map.empty;
    project_root;
  }

let files t = List.sort_uniq Path.compare t.readings.files
let places t = t.readings.places
let macros t = t.readings.macros
let have_been_read t = not (C_include.Map.is_empty t.readings.imported)
let header_of_struct t id = Body_id.Map.find_opt id t.readings.struct_headers

(* One import *)

(* What was found out about the structs, unions and enums of one import. A struct
   in others is asked about from each of them, so each answer is kept. *)
type known_records = {
  written_types : Written_types.t;
  are_complete : bool Clang.Table.t;  (** whether [complete] has members *)
  have_const_inside : bool Clang.Table.t;
  positions : int Clang.Table.t;
      (** of a struct with no tag among the children of the one around it *)
}

let no_known_records () =
  {
    written_types = Written_types.create ();
    are_complete = Clang.Table.create ();
    have_const_inside = Clang.Table.create ();
    positions = Clang.Table.create ();
  }

let remembered table cursor find =
  match Clang.Table.find_opt table cursor with
  | Some answer -> answer
  | None ->
      let answer = find () in
      Clang.Table.replace table cursor answer;
      answer

type 'probes import = {
  shared : t;
  headers : C_include.t;
  valid : 'probes Clang.cursor String.Map.t;
      (** the functions of the second reading with no error in them *)
  mutable structs : Body_id.Set.t;  (** the ones this import has given *)
  mutable without_body : Body_id.Set.t;
      (** the structs that it names and gives no body *)
  mutable types : Interface.t;
      (** of what this import declares, and of the structs that it defines *)
  mutable conflicts : string list;  (** the last one first *)
  own_copies : Own_copies.t;
  call_marks : Call_marks.t;
  records : known_records;
  alignments : int String.Map.t;
      (** of the structs that a typedef names, by that name. It can align more
          than the struct does. *)
}

let conflict import name =
  let message =
    Format.asprintf "`%s` is declared differently by the headers before it" name
  in
  import.conflicts <- message :: import.conflicts

(* Types *)

(* Where a type is. A struct is needed in full only for its value: `struct s
   make(void)` cannot be used if we don't know what is in `struct s`, but
   `struct s*` can, and so can a pointer to a function that takes one. *)
type position = Value | Pointee | Result

let rec first_name member =
  match Clang.name member with
  | _ when Clang.is_anonymous_member member ->
      List.find_map first_name (Declaration.members_of member)
  | "" -> None
  | name -> Some name

(* C has no offset of an anonymous member, but it has those of its members. In

     struct whole { char c; struct { int a; int b; }; };

   `b` is at 64 bits in `struct whole` and at 32 in the inner struct, so the
   inner one is at 32. Any member will do, and this takes the first. *)
let offset_in whole member =
  if Clang.is_anonymous_member member then
    first_name member
    |> Option.map (fun name ->
        Clang.member_bit_offset whole name
        - Clang.member_bit_offset (Clang.type_ member) name)
  else Some (Clang.field_bit_offset member)

(* Whether C has arrays of what has this size and alignment. A typedef can align a
   struct without making it longer, as glibc does with `__pthread_unwind_buf_t`:
   216 bytes that start at a multiple of 16. The second one in an array could not
   start there. *)
let can_be_in_array ~size ~alignment = size mod alignment = 0

(* How C lays out the struct or the union at [cursor], or [None] if it has an
   anonymous member with nothing in it that has a name. *)
let layout_of cursor members : C_include.layout option =
  let whole = Clang.type_ cursor in
  let offsets = List.filter_map (offset_in whole) members in
  if List.compare_lengths offsets members = 0 then
    Some { size = Clang.size whole; alignment = Clang.alignment whole; offsets }
  else None

(* An enum of C's is the integer that the C compiler has it be: unsigned if it
   has no negative enumerator and no type is written. *)
let integer_of_enum cursor =
  let enum = Clang.definition cursor |> Option.value ~default:cursor in
  match
    (Clang.shape (Clang.enum_type enum), Declaration.enumerators_of enum)
  with
  | Integer ty, _ :: _ -> Some ty
  | _ -> None

(* An enumerator can have another type than the enum: `int` if no type is
   written and `int` has the value of each. *)
let integer_of_enumerator child ~enum_type =
  match Clang.shape (Clang.type_ child) with Integer ty -> ty | _ -> enum_type

type 'unit members = {
  members : 'unit Clang.cursor list;
  layout : C_include.layout;
}

let alignments_of_typedefs declarations =
  let alignment declaration =
    let ty = Clang.type_ declaration in
    match (Clang.kind declaration, Clang.shape ty) with
    | Typedef, Record _ ->
        Some (Clang.name declaration, Clang.alignment_with_typedefs ty)
    | _, _ -> None
  in
  List.filter_map alignment declarations |> String.Map.of_list

(* C names a struct with no tag by its typedef, so it has the alignment of that.
   It is [None] if C has no arrays of it, as we could not write one. *)
let aligned_by_typedef { alignments; _ } name ({ layout; _ } as members) =
  let find name = String.Map.find_opt name alignments in
  match Option.and_then find name with
  | None -> Some members
  | Some alignment when can_be_in_array ~size:layout.size ~alignment ->
      Some { members with layout = { layout with alignment } }
  | Some _ -> None

let has_tag cursor =
  Written_types.own_name cursor
  |> Option.exists (fun name -> String.contains name ' ')

let is_record cursor =
  match Clang.kind cursor with Struct | Union -> true | _ -> false

(* The enums in a type, not those in the members of its structs. *)
let rec enums_in names ty : C_include.enum list =
  match Clang.shape ty with
  | Enumeration cursor ->
      let enum = Clang.definition cursor |> Option.value ~default:cursor in
      let enum_with integer =
        Written_types.find names enum
        |> Option.map (fun written : C_include.enum -> { written; integer })
      in
      integer_of_enum enum |> Option.and_then enum_with |> Option.to_list
  | Pointer inside | Array { element = inside; _ } | Unsized_array inside ->
      enums_in names inside
  | Function_type ->
      let { Clang.result; params; is_variadic = _ } = Clang.signature ty in
      List.concat_map (enums_in names) (result :: params)
  | Void | Bool | Integer _ | Floating _ | Record _ | Invalid | Unknown_shape ->
      []

(* The enums in the types of the members of the struct at [cursor], also of those
   in an anonymous one. *)
let rec enums_in_members names cursor =
  Declaration.members_of cursor
  |> List.concat_map (fun member ->
      if Clang.is_anonymous_member member then enums_in_members names member
      else enums_in names (Clang.type_ member))

(* What of a type is not implemented, as C writes it, or [None] if all of it is.
   For `_Complex double*` this is the `_Complex double` in it, which the error
   then names. *)
let rec unsupported records position ty =
  let this = Some (Clang.text ty) in
  match (Clang.shape ty, position) with
  | (Bool | Integer _ | Floating _), _ -> None
  | Void, (Pointee | Result) -> None
  | Void, Value -> this
  | Pointer pointee, _ -> unsupported records Pointee pointee
  | Record cursor, Pointee ->
      let cursor = Clang.definition cursor |> Option.value ~default:cursor in
      if Option.is_some (Written_types.find records.written_types cursor) then
        None
      else this
  | Record cursor, (Value | Result) ->
      let has_usable_alignment =
        has_tag cursor
        || can_be_in_array ~size:(Clang.size ty)
             ~alignment:(Clang.alignment_with_typedefs ty)
      in
      if is_complete records cursor && has_usable_alignment then None else this
  | Array { length; element }, _ ->
      if length > 0 then unsupported records Value element else this
  (* No type of Clam says that a function does not return, and C takes it for
     granted of one that is given for such a pointer. None says how a function is
     called either. *)
  | Function_type, Pointee when Option.is_some (Clang.function_attribute ty) ->
      Some (Clang.text_of_what_it_is ty)
  | Function_type, Pointee ->
      unsupported_in_signature records ~result:Pointee ~parameter:Pointee ty
  | Function_type, (Value | Result) -> this
  | Enumeration cursor, _ ->
      if Option.is_some (integer_of_enum cursor) then None else this
  | (Unsized_array _ | Invalid | Unknown_shape), _ -> this

and unsupported_in_signature records ~result:position ~parameter ty =
  let { Clang.result; params; is_variadic = _ } = Clang.signature ty in
  match unsupported records position result with
  | Some _ as text -> text
  | None -> List.find_map (unsupported_parameter records parameter) params

(* C has an array or a function there be a pointer to it: `int f(int numbers[])`
   takes an `int*`. *)
and unsupported_parameter records position ty =
  match Clang.shape ty with
  | Array { element; _ } | Unsized_array element ->
      unsupported records Pointee element
  | Function_type -> unsupported records Pointee ty
  | Void | Bool | Integer _ | Floating _ | Pointer _ | Record _ | Enumeration _
  | Invalid | Unknown_shape ->
      unsupported records position ty

(* C has no name for the type of an anonymous member, so what is in it gets its
   value by an assignment, which a `const` one can't have. *)
and has_const_inside records cursor =
  remembered records.have_const_inside cursor @@ fun () ->
  Declaration.members_of cursor
  |> List.exists (fun member ->
      let ty = Clang.type_ member in
      Clang.is_const ty
      ||
      match Clang.shape ty with
      | Record record ->
          Clang.definition record |> Option.exists (has_const_inside records)
      | Void | Bool | Integer _ | Floating _ | Pointer _ | Enumeration _
      | Array _ | Unsized_array _ | Function_type | Invalid | Unknown_shape ->
          false)

and is_complete records cursor =
  remembered records.are_complete cursor @@ fun () ->
  Option.is_some (complete records cursor)

(* The members of a struct or a union and its layout, if it can be used in
   full. *)
and complete records cursor =
  match Clang.definition cursor with
  | Some cursor
    when is_record cursor
         && (Clang.is_anonymous_member cursor
            || Option.is_some (Written_types.find records.written_types cursor)
            ) -> (
      let is_plain member =
        (Option.is_some (Clang.bit_width member)
        || Clang.is_anonymous_member member
        || not (String.equal (Clang.name member) ""))
        && Option.is_none (Clang.unavailable member)
        && Option.is_none (unsupported records Value (Clang.type_ member))
        && not
             (Clang.is_anonymous_member member
             && has_const_inside records member)
      in
      match Declaration.members_of cursor with
      | _ :: _ as members when List.for_all is_plain members ->
          layout_of cursor members
          |> Option.map (fun layout -> { members; layout })
      | _ -> None)
  | Some _ | None -> None

(* A header can be read by several paths. One of our own is in no file. *)
let same_for_every_path shared file =
  match Path.Map.find_opt file shared.readings.canonical with
  | Some canonical -> canonical
  | None ->
      let canonical = if Fs.exists file then Fs.canonicalize file else file in
      update shared (fun readings ->
          {
            readings with
            canonical = Path.Map.add file canonical readings.canonical;
          });
      canonical

(* Whether the header at [path] was found from the directory of the file that has
   the import. Clang writes such a path as that directory and the name:

     #include("../lib/item.h", "<stdio.h>")     in /home/me/app/main.clm

     /home/me/app/../lib/item.h                 found from the directory
     /usr/include/stdio.h                       not *)
let found { C_include.directory; names; _ } path : Symbol.Header_id.found =
  let is_named name =
    let name = Path.of_string name in
    (not (Path.is_absolute name)) && Path.equal path (Path.join directory name)
  in
  if (not (Path.is_absolute path)) || List.exists is_named names then
    From_directory
  else At_fixed_place

let header_id shared headers path =
  same_for_every_path shared path
  |> Symbol.Header_id.make ~project_root:shared.project_root
       ~found:(found headers path)

(* Where the struct at [cursor] is among the children of [parent]. All of them are
   numbered at once, as there can be many. *)
let position_in import parent cursor =
  let { positions; _ } = import.records in
  if not (Clang.Table.mem positions cursor) then
    Clang.children parent
    |> List.iteri (fun position child ->
        if is_record child then Clang.Table.replace positions child position);
  Clang.Table.find_opt positions cursor |> Option.get

(* The key of the struct at [cursor], as [C_key.record] says. *)
let rec record_key import cursor : C_key.record =
  let parent = Clang.parent cursor in
  match Clang.kind parent with
  | _ when has_tag cursor -> Tag (Clang.name cursor)
  | Struct | Union ->
      let index = position_in import parent cursor in
      Inside { parent = record_key import parent; index }
  | _ ->
      let { Clang.file; offset; _ } = Clang.place cursor in
      let file = Option.map (same_for_every_path import.shared) file in
      Untagged { file; offset; name = Written_types.own_name cursor }

let header_of { shared; headers; _ } cursor =
  (Clang.place cursor).file |> Option.map (header_id shared headers)

(* The header that a message about a struct can name. One with a tag is the same
   type in every header. *)
let naming_header import cursor =
  if has_tag cursor then None else header_of import cursor

(* The first definition counts, as in [record_place]. *)
let record_header ({ shared; _ } as import) id definition =
  let add header readings =
    {
      readings with
      struct_headers = Body_id.Map.add id header readings.struct_headers;
    }
  in
  if not (Body_id.Map.mem id shared.readings.struct_headers) then
    header_of import definition
    |> Option.iter (fun header -> update shared (add header))

(* An import that only declares it says how it is written too. *)
let record_in_c
    ({ shared; headers; records = { written_types; _ }; _ } : _ import) id
    definition =
  let is_defined = Option.is_some (Clang.definition definition) in
  let record written defined_in =
    let enums =
      if is_defined then enums_in_members written_types definition else []
    in
    update shared (fun readings ->
        {
          readings with
          structs_in_c =
            Body_id.Map.add id
              { written; defined_in; enums }
              readings.structs_in_c;
        })
  in
  match Body_id.Map.find_opt id shared.readings.structs_in_c with
  | Some { written; defined_in; _ } -> (
      match defined_in with
      (* Each import is read in one go, so if this one is there it is first. *)
      | first :: _ when C_include.equal first headers -> ()
      | _ -> if is_defined then record written (headers :: defined_in))
  | None ->
      Written_types.find written_types definition
      |> Option.iter (fun written ->
          record written (if is_defined then [ headers ] else []))

let same_bits (a : Ty.bits) (b : Ty.bits) =
  a.width = b.width && Ty.agrees a.laid_out_as b.laid_out_as

let same_member_list (a : Ty.member iarray) (b : Ty.member iarray) =
  Iarray.equal
    (fun (a : Ty.member) (b : Ty.member) ->
      Option.equal String.equal a.name b.name
      && Ty.slots_agree a.slot b.slot
      && Option.equal same_bits a.bits b.bits)
    a b

let same_members (a : Ty.members) (b : Ty.members) =
  Option.equal C_include.equal_layout a.layout b.layout
  && same_member_list a.members b.members

let same_body (a : Ty.body) (b : Ty.body) =
  match (a, b) with
  | Members a, Members b | Alternatives a, Alternatives b -> same_members a b
  | Members _, Alternatives _ | Alternatives _, Members _ -> false
  | Cases _, _ | _, Cases _ -> failwith "an enum union of C's"

(* [give import change] adds to what this import gives. [give_new import change]
   also adds to what all imports give, for what no earlier import gave. *)
let give import change = import.types <- change import.types

let give_new import change =
  give import change;
  update import.shared (fun readings ->
      { readings with interface = change readings.interface })

let with_body id body (interface : Interface.t) =
  { interface with structs = Structs.add id body interface.structs }

let with_nodiscard ty mark (interface : Interface.t) =
  let nodiscard = Interface.Nodiscard_types.add ty mark interface.nodiscard in
  { interface with nodiscard }

let qualifiers ty : Ty.qualifiers =
  {
    access =
      {
        constness = (if Clang.is_const ty then Const else Mutable);
        volatility = (if Clang.is_volatile ty then Volatile else Stable);
      };
    aliasing = (if Clang.is_restrict ty then Restrict else May_alias);
  }

(* The alignment that [ty] has in Clam if no typedef gives it another one. It is
   [None] for what has no size. An array has that of its elements. *)
let rec own_alignment import ty =
  match Clang.shape ty with
  | Record cursor -> (
      let definition =
        Clang.definition cursor |> Option.value ~default:cursor
      in
      let by_typedef =
        Written_types.own_name definition
        |> Option.and_then (fun name ->
            String.Map.find_opt name import.alignments)
      in
      match (by_typedef, Clang.definition cursor) with
      | Some _, _ -> by_typedef
      | None, Some _ -> Some (Clang.alignment ty)
      | None, None -> None)
  | Array { element; _ } | Unsized_array element -> own_alignment import element
  | Bool | Integer _ | Floating _ | Pointer _ | Enumeration _ ->
      Some (Clang.alignment ty)
  | Void | Function_type | Invalid | Unknown_shape -> None

(* What the typedefs in [ty], as it is written, say about the alignment:

     typedef struct desc desc_t __attribute__((aligned(16)));    desc_t    More 16
     typedef desc_t ring_t[4];                                   ring_t    More 16 *)
let alignment import ty : Ty.alignment =
  own_alignment import ty
  |> Option.fold ~none:Qualifier.Own ~some:(fun own ->
      Qualifier.relative_alignment ~own (Clang.alignment_with_typedefs ty))

(* Of a type that is supported. *)
let rec slot import ty : Ty.slot =
  let unqualified : Ty.slot =
    match Clang.shape ty with
    | Void -> Ty.mutable_ Void
    | Bool -> Ty.mutable_ Bool
    | Integer integer -> Ty.mutable_ (Integer integer)
    | Floating floating -> Ty.mutable_ (Floating floating)
    | Pointer pointee ->
        let pointer = Ty.pointer_to (slot import pointee) in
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
  Ty.qualify (qualifiers ty) unqualified |> Ty.aligned (alignment import ty)

(* The type of a function that a pointer points to, as in a typedef, a member or
   a parameter. It has the `restrict` on a parameter itself as it is written, as
   it is written once:

     typedef int ( *printer)(const char *restrict, ...);    int(const char*? restrict, ...)*?

   A function that is declared has the `restrict` of all its declarations
   ([declared_signature]). *)
and signature import ty : Ty.signature =
  let { Clang.result; params; is_variadic } = Clang.signature ty in
  {
    params = Iarray.of_list (List.map (parameter import) params);
    result = returned import result;
    is_variadic;
  }

and returned import ty = Ty.drop_outer_restrict (slot import ty).ty

(* A parameter with the `restrict` on it, if there is one. *)
and parameter import ty : Ty.t =
  match Clang.shape ty with
  | Array { element; _ } | Unsized_array element ->
      let element = slot import element |> Ty.inside (qualifiers ty).access in
      Optional (Ty.pointer_to element)
  | Function_type -> Optional (Ty.pointer_to (slot import ty))
  | Void | Bool | Integer _ | Floating _ | Pointer _ | Record _ | Enumeration _
  | Invalid | Unknown_shape ->
      (slot import ty).ty

(* The struct or union at [cursor], with its body added to what is known if this
   is the first time that this import meets it. One that cannot be used in full
   has no body in this import, and is noted in [without_body]. *)
and record import cursor : Ty.t =
  let definition = Clang.definition cursor |> Option.value ~default:cursor in
  let name = Written_types.own_name definition in
  let header = naming_header import definition in
  let id = Body_id.of_c ?header (record_key import definition) ~name in
  let ty : Ty.t =
    match Clang.kind definition with Union -> Union id | _ -> Struct id
  in
  record_in_c import id definition;
  (if not (Body_id.Set.mem id import.structs) then
     match
       complete import.records cursor
       |> Option.and_then (aligned_by_typedef import name)
     with
     | Some members ->
         import.structs <- Body_id.Set.add id import.structs;
         record_header import id definition;
         Header_attributes.nodiscard definition
         |> Option.iter (fun mark -> give_new import (with_nodiscard ty mark));
         define import id (Clang.kind definition) members
     | None -> import.without_body <- Body_id.Set.add id import.without_body);
  ty

(* Adds the body of a struct. Its [id] is known before its members are read, as
   they can point to it: `struct node { struct node* next; };`. *)
and define import id kind { members; layout } =
  let member cursor offset : Ty.member =
    let ty = Clang.type_ cursor in
    let slot = slot import ty in
    {
      name =
        (match Clang.name cursor with
        | _ when Clang.is_anonymous_member cursor -> None
        | "" -> None
        | name -> Some name);
      slot;
      bits =
        Clang.bit_width cursor
        |> Option.map (fun width : Ty.bits -> { width; laid_out_as = slot.ty });
      is_unaligned =
        (let alignment = Clang.alignment_with_typedefs ty in
         layout.alignment < alignment || offset mod (8 * alignment) <> 0);
    }
  in
  let members = Iarray.of_list (List.map2 member members layout.offsets) in
  let layout = Some layout in
  let body : Ty.body =
    match kind with
    | Clang.Union -> Alternatives { members; layout }
    | _ -> Members { members; layout }
  in
  match Structs.find_opt id import.shared.readings.interface.structs with
  | Some earlier when not (same_body earlier body) ->
      Body_id.name id
      |> Option.value ~default:"an unnamed type"
      |> conflict import
  | Some earlier -> give import (with_body id earlier)
  | None -> give_new import (with_body id body)

(* Declarations *)

type entry = Modules.entity Modules.entry

let known kind symbol : entry =
  let completeness : Modules.completeness =
    match (kind : Modules.entity_kind) with
    | Function | Variable -> Extern
    | Type | Constant -> Defined
  in
  Known
    { symbol; kind; completeness; sameness = Same_symbol; deprecated = None }

let not_implemented name reason : entry =
  Unusable (Not_implemented (Format.asprintf "`%s`, %s, is" name reason))

let uses_type name text =
  not_implemented name (Format.asprintf "which uses the C type `%s`" text)

(* [pointed_to ty] is the type of the function that [ty] points to, if it is a
   pointer to one, and [with_pointed_to ty signature] is [ty] that points to a
   function of type [signature] instead. *)
let pointed_to : Ty.t -> Ty.signature option = function
  | Pointer { pointee = Function signature; _ }
  | Optional (Pointer { pointee = Function signature; _ }) ->
      Some signature
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Slice _ | Error ->
      None

let with_pointed_to (ty : Ty.t) signature : Ty.t =
  match ty with
  | Pointer pointer -> Pointer { pointer with pointee = Function signature }
  | Optional (Pointer pointer) ->
      Optional (Pointer { pointer with pointee = Function signature })
  | Integer _ | Floating _ | Bool | Void | Optional _ | Nullptr | Function _
  | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _
  | Error ->
      failwith "a function pointed to by what is no pointer"

let never_null : Ty.t -> Ty.t = function
  | Optional ty -> ty
  | ( Integer _ | Floating _ | Bool | Void | Pointer _ | Nullptr | Function _
    | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
    | Slice _ | Error ) as ty ->
      ty

let may_be_null : Ty.t -> bool = function
  | Optional _ -> true
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Nullptr | Function _
  | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _
  | Error ->
      false

(* A caller promises two things about a pointer that is a parameter: a `restrict`
   on it, and that it is not null. The function can promise that its result is
   not null. C leaves all of them out when it compares two declarations. [without_promises signature] is [signature] without them. They
   are left out in a function that a parameter or the result points to as well. *)
let rec without_promises (signature : Ty.signature) =
  let in_pointed_to ty =
    match pointed_to ty with
    | Some inner -> with_pointed_to ty (without_promises inner)
    | None -> ty
  in
  {
    signature with
    params =
      Iarray.map
        (fun ty -> in_pointed_to (never_null (Ty.drop_outer_restrict ty)))
        signature.params;
    result = in_pointed_to (never_null signature.result);
  }

(* Which promises two declarations of a function ask for together. *)
type promises_of =
  | Both
      (** a `restrict` only where both have it, and not null where one of them
          says so, as all the declarations in a file *)
  | Later  (** those of the later, the new declaration *)

(* [with_promises_of which earlier later] is [earlier] with the promises that
   [which] gives. [earlier] and [later] agree without them.
   With [Both], a function of a header has the `restrict` that all its
   declarations have, and is given no null where one of them forbids it, and gives
   none if one of them says so, in whichever order they come:

     int f(int *restrict p);   int f(int *p);                            int(int*?)
     int g(int *p);            int g(int *p) __attribute__((nonnull));   int(int* )

   The same holds in a function that a parameter or the result points to:

     int apply(int ( *f)(char *restrict to));
     int apply(int ( *f)(char *to));              apply is an int(int(char*?)*?) *)
let rec with_promises_of which (earlier : Ty.signature) (later : Ty.signature) =
  let in_pointed_to earlier later =
    match (pointed_to earlier, pointed_to later) with
    | Some inner, Some other ->
        with_pointed_to earlier (with_promises_of which inner other)
    | None, _ | _, None -> earlier
  in
  let with_null_of earlier later pointer =
    let is_optional =
      match which with
      | Both -> may_be_null earlier && may_be_null later
      | Later -> may_be_null later
    in
    if is_optional then Ty.Optional pointer else pointer
  in
  let parameter earlier later =
    let aliasing : Ty.aliasing =
      match (which, Ty.aliasing earlier, Ty.aliasing later) with
      | Both, Restrict, Restrict -> Restrict
      | Both, Restrict, May_alias | Both, May_alias, (Restrict | May_alias) ->
          May_alias
      | Later, _, aliasing -> aliasing
    in
    never_null (in_pointed_to earlier later)
    |> Ty.with_outer_aliasing aliasing
    |> with_null_of earlier later
  in
  let result earlier later =
    never_null (in_pointed_to earlier later) |> with_null_of earlier later
  in
  {
    earlier with
    params = Iarray.map2 parameter earlier.params later.params;
    result = result earlier.result later.result;
  }

(* C wants the first declaration to be `noreturn` if any is, and clang takes any
   of them. *)
let with_noreturn_of (a : Interface.returns) (b : Interface.returns) :
    Interface.returns =
  match (a, b) with
  | Returns, Returns -> Returns
  | Never_returns, _ | _, Never_returns -> Never_returns

(* What [earlier] and [later], two declarations of one value, declare together,
   or [None] if they disagree. It is as [earlier] has it, with the promises of
   a function that [which] gives. *)
let combine which (earlier : Interface.kind) (later : Interface.kind) :
    Interface.kind option =
  let if_ agrees = if agrees then Some earlier else None in
  match (earlier, later) with
  | Function a, Function b ->
      if
        Ty.signatures_agree
          (without_promises a.signature)
          (without_promises b.signature)
      then
        Some
          (Function
             {
               a with
               signature = with_promises_of which a.signature b.signature;
               returns = with_noreturn_of a.returns b.returns;
               nodiscard =
                 (match a.nodiscard with
                 | Some _ as mark -> mark
                 | None -> b.nodiscard);
             })
      else None
  | Variable a, Variable b -> if_ (Ty.slots_agree a b)
  | Constant _, Constant _ -> if_ true
  | Expression a, Expression b ->
      if_ (a.gives = b.gives && Ty.slots_agree a.slot b.slot)
  | (Function _ | Variable _ | Constant _ | Expression _), _ -> None

let record_read_order import : Interface.linkage -> unit = function
  | C_header entity ->
      update import.shared (fun readings ->
          {
            readings with
            read_order =
              Entities.add entity readings.entities_read readings.read_order;
            entities_read = readings.entities_read + 1;
          })
  | Native | C_symbol -> ()

let with_value symbol value (interface : Interface.t) =
  { interface with values = Symbol.Map.add symbol value interface.values }

let join_values (earlier : Interface.value) (later : Interface.value) =
  match combine Both earlier.kind later.kind with
  | Some kind -> { earlier with kind }
  | None -> failwith "two imports that declare a value differently"

let join_types (earlier : Interface.t) (later : Interface.t) =
  {
    (Interface.union earlier { later with values = Symbol.Map.empty }) with
    values =
      Symbol.Map.union
        (fun _ earlier later -> Some (join_values earlier later))
        earlier.values later.values;
  }

let rec same_promises (a : Ty.signature) (b : Ty.signature) =
  let in_pointed_to a b =
    match (pointed_to a, pointed_to b) with
    | Some a, Some b -> same_promises a b
    | None, _ | _, None -> true
  in
  let parameter a b =
    Ty.aliasing a = Ty.aliasing b
    && may_be_null a = may_be_null b
    && in_pointed_to a b
  in
  Iarray.equal parameter a.params b.params
  && may_be_null a.result = may_be_null b.result
  && in_pointed_to a.result b.result

let promises_agree (a : Interface.value) (b : Interface.value) =
  match (a.kind, b.kind) with
  | Function a, Function b -> same_promises a.signature b.signature
  | (Function _ | Variable _ | Constant _ | Expression _), _ -> true

(* A value that an earlier import has too stays as that one has it, with the
   headers of that import, which the C of a module includes for it. A function
   asks for the promises about its parameters that this import's own declarations
   ask for, as a file that reaches only this import sees them. What all imports
   declare ([readings.interface]) keeps the first declaration, as it is only
   there to find the conflicts, and these leave out the promises:

     plain.h    int f(int *out);             read first: an int(int*?)
     strict.h   int f(int *restrict out);    f of this import is an
                                             int(int*? restrict) *)
let add_value import symbol kind linkage =
  match Symbol.Map.find_opt symbol import.shared.readings.interface.values with
  | Some earlier -> (
      let own =
        match Symbol.Map.find_opt symbol import.types.values with
        | Some own -> combine Both own.kind kind
        | None -> combine Later earlier.kind kind
      in
      match (combine Both earlier.kind kind, own) with
      | Some _, Some own ->
          give import (with_value symbol { earlier with kind = own })
      | None, _ | _, None -> conflict import (Symbol.name symbol))
  | None ->
      give_new import (with_value symbol { kind; linkage });
      record_read_order import linkage

(* The first declaration counts, and a definition from any import. *)
let record_place import symbol cursor =
  let defined =
    Clang.definition cursor |> Option.and_then Declaration.place_of
  in
  let add places readings =
    { readings with places = Symbol.Map.add symbol places readings.places }
  in
  let places =
    match Symbol.Map.find_opt symbol import.shared.readings.places with
    | Some ({ defined = None; _ } as earlier) -> Some { earlier with defined }
    | Some { defined = Some _; _ } as earlier -> earlier
    | None ->
        Declaration.place_of cursor
        |> Option.map (fun declared -> { declared; defined })
  in
  places |> Option.iter (fun places -> update import.shared (add places))

(* Functions and variables. The C that uses one includes its headers. *)

let from_header import cursor name ~static ~only_called ~call_warning kind =
  let key : C_key.t =
    if Declaration.is_internal cursor then
      Evaluated { name; headers = import.headers }
    else Linked name
  in
  let symbol = Symbol.of_c key name in
  add_value import symbol kind
    (C_header
       {
         headers = import.headers;
         use = Value name;
         static;
         only_called;
         call_warning;
         enums = enums_in import.records.written_types (Clang.type_ cursor);
       });
  record_place import symbol cursor;
  symbol

(* The type of the function that [cursor] declares, with the promises that
   this declaration has. [combine] puts those of all
   declarations together. *)
let declared_signature import cursor : Ty.signature =
  let { Clang.result; params = _; is_variadic } =
    Clang.signature (Clang.type_ cursor)
  in
  let marked = Never_null.of_function cursor in
  let unless_marked is_marked ty = if is_marked then never_null ty else ty in
  let declared ty is_marked = unless_marked is_marked (parameter import ty) in
  {
    params =
      List.map2 declared (Clang.parameters cursor) marked.parameters
      |> Iarray.of_list;
    result = unless_marked marked.result (returned import result);
    is_variadic;
  }

let returns cursor : Interface.returns =
  let by_its_type =
    Clang.function_attribute (Clang.type_ cursor) = Some Never_returns
  in
  if by_its_type || Header_attributes.is_noreturn (Clang.head cursor) then
    Never_returns
  else Returns

(* An enum of a header is an integer, so what its attribute says is with each
   function that returns one. *)
let nodiscard_of function_ =
  match Header_attributes.nodiscard function_ with
  | Some _ as mark -> mark
  | None -> (
      match Clang.shape (Clang.signature (Clang.type_ function_)).result with
      | Enumeration enum ->
          Clang.definition enum |> Option.and_then Header_attributes.nodiscard
      | Void | Bool | Integer _ | Floating _ | Pointer _ | Record _ | Array _
      | Unsized_array _ | Function_type | Invalid | Unknown_shape ->
          None)

let function_to_call import cursor name ~call_warning : entry =
  let ty = Clang.type_ cursor in
  match
    unsupported_in_signature import.records ~result:Result ~parameter:Value ty
  with
  | Some text -> uses_type name text
  | None ->
      let static = Own_copies.of_function import.own_copies cursor in
      let only_called =
        match Clang.function_attribute ty with
        | Some Called_differently -> Some (Clang.text_of_what_it_is ty)
        (* It can be given where one that returns can be. *)
        | Some Never_returns | None -> None
      in
      Function
        {
          signature = declared_signature import cursor;
          constexpr = Not_constexpr;
          params = Declared_in_c;
          returns = returns cursor;
          nodiscard = nodiscard_of cursor;
        }
      |> from_header import cursor name ~static ~only_called ~call_warning
      |> known Function

let function_ import cursor name : entry =
  match Call_marks.find name import.call_marks with
  | Some (Warning text) ->
      function_to_call import cursor name ~call_warning:(Some text)
  | Some (Error _) | None ->
      function_to_call import cursor name ~call_warning:None

(* A `_Thread_local` variable is an expression that is evaluated at each use, as
   its address is not a constant. *)
let variable import cursor name =
  let ty = Clang.type_ cursor in
  match unsupported import.records Value ty with
  | Some text -> uses_type name text
  | None ->
      let slot = slot import ty in
      let kind : Interface.kind =
        if Clang.is_thread_local cursor then Expression { slot; gives = Place }
        else Variable slot
      in
      let static = Own_copies.of_variable import.own_copies cursor in
      from_header import cursor name ~static ~only_called:None
        ~call_warning:None kind
      |> known Variable

(* What the header says of a declaration, if it forbids its use. *)
let forbidden import cursor ~name : Modules.forbidden option =
  let marked_error () : Modules.forbidden option =
    match (Clang.kind cursor, Call_marks.find name import.call_marks) with
    | Function, Some (Error text) -> Some { name; mark = Marked_error; text }
    | _ -> None
  in
  match Clang.unavailable cursor with
  | Some text -> Some { name; mark = Marked_unavailable; text }
  | None -> marked_error ()

(* What [entry] makes of a declaration, unless the header forbids its use. C has
   an error for each use, so nothing that we generate may name it. *)
let unless_forbidden import cursor name (entry : unit -> entry) : entry =
  match forbidden import cursor ~name with
  | Some forbidden -> Unusable (Forbidden forbidden)
  | None -> entry ()

(* [ty] is what the typedef or the tag at [cursor] stands for. It is without the
   alignment that the typedef itself gives, which is only in the type of
   [cursor]. *)
let type_entry import cursor name ty : entry =
  match unsupported import.records Pointee ty with
  | Some text -> uses_type name text
  | None ->
      let slot =
        slot import ty |> Ty.aligned (alignment import (Clang.type_ cursor))
      in
      let symbol =
        Symbol.of_c (Typedef { name; headers = import.headers }) name
      in
      give_new import (fun interface ->
          { interface with types = Symbol.Map.add symbol slot interface.types });
      record_place import symbol cursor;
      Known
        {
          symbol;
          kind = Type;
          completeness = Defined;
          sameness = Same_c_type slot;
          deprecated = None;
        }

let typedef import cursor name =
  type_entry import cursor name (Clang.underlying cursor)

let constant_key name : Interface.constant -> C_key.t = function
  | Integer_constant { ty; value } ->
      let ty = Format.asprintf "%a" Integer.pp ty in
      Constant { name; ty; value = Z.to_string value; usable = Everywhere }
  | Floating_constant { origin = Clam_constant; _ } ->
      failwith "a macro of C's that Clam declares"
  | Floating_constant { ty; value; origin = C_macro usable } ->
      let ty = Format.asprintf "%a" Floating.pp ty in
      Constant
        {
          name;
          ty;
          value = Format.asprintf "%a" Floating.pp_value value;
          usable;
        }
  | C_string { units; _ } ->
      let value =
        Iarray.to_list units |> List.map string_of_int |> String.concat " "
      in
      Constant { name; ty = "string"; value; usable = Everywhere }
  | Null -> Constant { name; ty = "nullptr"; value = ""; usable = Everywhere }
  | Enumerator _ -> failwith "an enumerator of C's with a type of its own"
  | Enum_constant _ -> failwith "a macro of C's that is a value of an enum"
  | Bool_constant _ -> failwith "a macro of C's that is a `bool`"

let constant import cursor name constant =
  let symbol = Symbol.of_c (constant_key name constant) name in
  add_value import symbol (Constant constant) C_symbol;
  record_place import symbol cursor;
  known Constant symbol

let enumerators import enum =
  let integer = integer_of_enum enum in
  let entry child : entry =
    let name = Clang.name child in
    match integer with
    | Some enum_type ->
        let ty = integer_of_enumerator child ~enum_type in
        let value = Clang.enumerator_value ~enum child in
        constant import child name (Integer_constant { ty; value })
    | None -> uses_type name (Clang.text (Clang.type_ enum))
  in
  let allowed child =
    let name = Clang.name child in
    (name, unless_forbidden import child name (fun () -> entry child))
  in
  Declaration.enumerators_of enum |> List.map allowed

(* C gives what is declared inside a struct the scope that the struct has. *)
let rec declaration import cursor =
  let name = Clang.name cursor in
  let named entry = [ (name, unless_forbidden import cursor name entry) ] in
  match Clang.kind cursor with
  | Function -> named (fun () -> function_ import cursor name)
  | Variable -> named (fun () -> variable import cursor name)
  | Typedef -> named (fun () -> typedef import cursor name)
  | Enum -> enumerators import cursor
  | Struct | Union ->
      Clang.children cursor |> List.concat_map (declaration import)
  | Enumerator | Field | Macro | Reference | Type_reference | Wrapper
  | Asm_label | Must_be_used | String_literal | Compound_literal | Size | Other
    ->
      []

(* Tags. The name of the entry is as C writes it, so that it is not a
   typedef's. *)

let tag import cursor kind : Modules.tag =
  let ty = Clang.type_ cursor in
  let name = Clang.text ty in
  let entry () = type_entry import cursor name ty in
  { kind; entry = unless_forbidden import cursor name entry }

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
  | Type_reference | Wrapper | Asm_label | Must_be_used | String_literal
  | Compound_literal | Size | Other ->
      []

(* Macros

   C does not say what type a macro has, or whether it is an expression at all.
   So we ask clang: we write a few lines of C that use the macro, have clang
   read them after the headers, and look at what became of each. Such a line is
   called a probe. No probe is ever compiled or run.

   For `#define TICK (tick(), 3)`, the first probe and the tree that clang makes
   of it are

     void clam_value_0(void) { __auto_type clam_value = (TICK); }

     FunctionDecl  clam_value_0
       VarDecl     clam_value : int          its type is that of the macro,
         ParenExpr                         and clang works out its value: 3
           BinaryOperator  ,
             CallExpr      tick
             IntegerLiteral

   But `TICK` is no constant: `tick()` has to be called. The second probe shows
   that, as clang rejects it:

     void clam_constant_0(void) { static __auto_type clam_value = (TICK); }

     error: initializer element is not a compile-time constant

   So most probes answer a question by being valid or not. [macro] puts the
   answers together. The number is that of the macro in the list of all. *)

let constant_probe = Format.asprintf "clam_constant_%d"
let constexpr_probe = Format.asprintf "clam_constexpr_%d"
let null_probe = Format.asprintf "clam_null_%d"
let place_probe = Format.asprintf "clam_place_%d"
let result_probe = Format.asprintf "clam_result_%d"
let outside_probe = Format.asprintf "clam_outside_%d"
let elsewhere_probe = Format.asprintf "clam_elsewhere_%d"

(* The probes of a macro that can be an expression. Each is one line, so that
   the line of an error says which probe it is in. In order, they ask:

   - value: Is it an expression? And if so, of what type and value? The variable
     is in a function, where its initializer need not be constant.
   - constant: Is it a constant? The initializer of a `static` has to be one, so
     what has an effect is an error.
   - constexpr: Can it be the value of a `constexpr` constant? `(0.0 / 0.0)` is
     a constant, and cannot.
   - null: Is it a null pointer constant? A conditional with it and an `int*` is
     an `int*` only then, or if the macro is an `int*` itself.
   - place: Does it have an address, as a variable does?
   - result: Can a function return it? The comma before it makes a pointer of an
     array or a function, as C does nearly everywhere.
   - text: What does it expand to?
   - outside: Does it mean something outside of a function? With `__func__` in
     it this is an error. *)
let probes_of i name =
  [
    Probe.value_probe i name;
    Format.asprintf "void %s(void) { static __auto_type clam_value = (%s); }\n"
      (constant_probe i) name;
    Format.asprintf
      "void %s(void) { constexpr typeof((%s)) clam_value = (%s); }\n"
      (constexpr_probe i) name name;
    Format.asprintf "void %s(void) { _Generic(1 ? (%s) : (int*)0, int*: 0); }\n"
      (null_probe i) name;
    Format.asprintf "typeof((%s))* %s(void) { return &(%s); }\n" name
      (place_probe i) name;
    Format.asprintf "typeof(((void)0, (%s))) %s(void) { return (%s); }\n" name
      (result_probe i) name;
    Probe.expansion_probe (Probe.expansion_name i) name;
    Format.asprintf "void %s(typeof((%s))* value);\n" (outside_probe i) name;
  ]

(* The expansions again, on other lines and as if in another file. A macro with
   `__LINE__` in it expands to another number here than in its text probe. *)
let probes_elsewhere names =
  "#line 1 \"clam-elsewhere.c\"\n"
  :: List.mapi
       (fun i name -> Probe.expansion_probe (elsewhere_probe i) name)
       names

(* Whether the headers leave a macro defined, and have no `#undef` of it. Its
   name is not replaced inside of another. *)
let defined_probe = Format.asprintf "clam_defined_%s"

let probe_defined name =
  Format.asprintf {|#ifdef %s
void %s(void);
#endif
|} name (defined_probe name)

let is_from_file cursor = Option.is_some (Clang.place cursor).file

let closing_bracket = function
  | "(" -> Some ")"
  | "[" | "<:" -> Some "]"
  | "{" | "<%" -> Some "}"
  | _ -> None

let closed_bracket = function
  | (")" | "]" | "}") as bracket -> Some bracket
  | ":>" -> Some "]"
  | "%>" -> Some "}"
  | _ -> None

(* Whether each bracket in some tokens is closed by one of its kind. [expected]
   is what closes each bracket that is open, the innermost first. `<:` and the
   like are other ways to write brackets in C. *)
let rec are_balanced ?(expected = []) = function
  | [] -> List.is_empty expected
  | token :: rest -> (
      match (closing_bracket token, closed_bracket token, expected) with
      | Some closing, _, _ -> are_balanced ~expected:(closing :: expected) rest
      | None, None, _ -> are_balanced ~expected rest
      | None, Some bracket, next :: expected when String.equal bracket next ->
          are_balanced ~expected rest
      | None, Some _, _ -> false)

(* The macros whose brackets do not match, and those that use one:

     #define BEGIN {            does not match
     #define START BEGIN        uses one that does not

   [macros] has the tokens of each. [with_users] adds the macros that use one of
   [found] until there are no more. *)
let unbalanced macros =
  let rec with_users found =
    let uses_one tokens =
      List.exists (fun name -> String.Set.mem name found) tokens
    in
    let more =
      String.Map.filter
        (fun name tokens -> uses_one tokens && not (String.Set.mem name found))
        macros
    in
    if String.Map.is_empty more then found
    else
      with_users
        (String.Map.fold (fun name _ -> String.Set.add name) more found)
  in
  String.Map.filter (fun _ tokens -> not (are_balanced tokens)) macros
  |> String.Map.to_seq
  |> Seq.map (fun (name, _) -> name)
  |> String.Set.of_seq |> with_users

type 'unit macros = {
  readable : (string * 'unit Clang.cursor) list;  (** those that have probes *)
  unreadable : (string * Modules.unusable_macro) list;
}

(* `#define _STDIO_H`. The first token of a definition is the name. *)
let is_empty_macro = function [ _ ] -> true | _ -> false

(* The last definition of each, by name. Two kinds without parameters are not
   readable:

     #define BEGIN {     the bracket that it opens in a probe would take in all
                         the probes after it
     #define _STDIO_H    every probe of it is an error, and a header can have
                         hundreds *)
let macros_of unit_ declarations =
  let macros =
    declarations
    |> List.filter (fun cursor ->
        Clang.kind cursor = Clang.Macro && is_from_file cursor)
    |> List.map (fun cursor -> (Clang.name cursor, cursor))
    |> List.to_seq |> String.Map.of_seq
  in
  let tokens = String.Map.map (Clang.tokens unit_) macros in
  let unbalanced = unbalanced tokens in
  let readable, unreadable =
    String.Map.bindings macros
    |> List.partition_map (fun (name, cursor) ->
        if Clang.is_function_like cursor then
          Either.Right (name, Modules.Has_parameters)
        else if
          String.Set.mem name unbalanced
          || is_empty_macro (String.Map.find name tokens)
        then Right (name, No_usable_expression)
        else Left (name, cursor))
  in
  { readable; unreadable }

let record_macros shared { readable; unreadable } =
  let without_parameters =
    List.map (fun (name, _) -> name) readable
    @ List.filter_map
        (fun (name, reason) ->
          match (reason : Modules.unusable_macro) with
          | Has_parameters -> None
          | No_usable_expression -> Some name)
        unreadable
  in
  update shared (fun readings ->
      {
        readings with
        macros =
          String.Set.union
            (String.Set.of_list without_parameters)
            readings.macros;
      })

(* The declaration that an initializer is only the name of: `ticks` for the
   macro `#define COUNTER ticks`, and [None] for `(ticks + 1)`. *)
let rec name_it_stands_for cursor =
  match (Clang.kind cursor, Clang.children cursor) with
  | Reference, _ -> Some (Clang.name (Clang.referenced cursor))
  | Wrapper, [ inner ] -> name_it_stands_for inner
  | _ -> None

let c_string cursor : Interface.constant option =
  match Clang.shape (Clang.type_ cursor) with
  | Array { element; _ } -> (
      match Clang.shape element with
      | Integer (Plain_char _ as element) ->
          Some
            (C_string
               {
                 element;
                 units =
                   Iarray.of_list (Probe.units_written (Clang.name cursor));
               })
      | _ -> None)
  | _ -> None

(* The constant that the macro with number [i] is, or [None] if it has to be
   evaluated at each use. [probe] is the variable of its value probe.

   A number needs a valid constant probe as well as a value, as clang also gives
   a value for what has an effect: 3 for `(tick(), 3)`. *)
let macro_constant import i probe : Interface.constant option =
  let is_valid probe = String.Map.mem (probe i) import.valid in
  let is_null () = is_valid null_probe in
  match Clang.shape (Clang.type_ probe) with
  | (Integer _ | Floating _) when not (is_valid constant_probe) -> None
  | Integer ty ->
      Clang.integer_value probe
      |> Option.map (fun value -> Interface.Integer_constant { ty; value })
  (* libclang gives its value as a `double`, which may not have it. *)
  | Floating (Long_double _) -> None
  | Floating ((Float | Double) as ty) ->
      Clang.floating_value probe
      |> Option.map (fun value ->
          let usable : Interface.usable =
            if is_valid constexpr_probe then Everywhere else Not_in_constant
          in
          Interface.Floating_constant { ty; value; origin = C_macro usable })
  | Pointer pointee when Clang.shape pointee = Void && is_null () -> Some Null
  | Unknown_shape when is_null () -> Some Null
  | _ ->
      Clang.children probe
      |> List.find_map Probe.string_inside
      |> Option.and_then c_string

(* The type of the place that the macro is, as `int` for `#define COUNT ticks`.
   The place probe returns its address, so it is what that points to. [None] if
   the macro is no place, or is a function. *)
let place_type import i =
  String.Map.find_opt (place_probe i) import.valid
  |> Option.and_then (fun cursor ->
      match Clang.shape (Clang.signature (Clang.type_ cursor)).result with
      | Pointer pointee when Clang.shape pointee <> Function_type ->
          Some pointee
      | _ -> None)

let expansion import i = Probe.expansion (Probe.expansion_name i) import.valid

(* Why a macro cannot be evaluated here for the place that uses it: `__LINE__`
   is another number there, and `__func__` another name. *)
let depends_on_place import i =
  if not (String.Map.mem (outside_probe i) import.valid) then
    Some "which has a meaning only inside a C function"
  else if
    not
      (Option.equal String.equal (expansion import i)
         (Probe.expansion (elsewhere_probe i) import.valid))
  then Some "whose value depends on where it is used"
  else None

(* The entry of a macro that is evaluated at each use: a place if it has an
   address, and otherwise a value, if a function could return it. *)
let macro_expression import i cursor name probe =
  let expression ty gives =
    match unsupported import.records Value ty with
    | Some text -> uses_type name text
    | None ->
        let symbol =
          Symbol.of_c (Evaluated { name; headers = import.headers }) name
        in
        let static = Own_copies.of_macro import.own_copies probe in
        Expression { slot = slot import ty; gives }
        |> Fun.flip (add_value import symbol)
             (C_header
                {
                  headers = import.headers;
                  use = Value name;
                  static;
                  only_called = None;
                  call_warning = None;
                  enums = enums_in import.records.written_types ty;
                });
        record_place import symbol cursor;
        known Variable symbol
  in
  match place_type import i with
  | Some ty -> expression ty Place
  | None when String.Map.mem (result_probe i) import.valid ->
      expression (Clang.type_ probe) Value
  | None -> not_implemented name "whose value a function cannot return"

(* The first name in the expression [cursor] that the header forbids: `before` in
   `(before(1) + 1)`, and the member in `pair->old`. *)
let rec forbidden_inside import cursor =
  let named =
    Clang.named_by cursor
    |> Option.and_then (fun declaration ->
        forbidden import declaration ~name:(Clang.name declaration))
  in
  match named with
  | Some _ -> named
  | None -> Clang.children cursor |> List.find_map (forbidden_inside import)

(* What the macro with number [i] becomes, by the first of these that fits:

     its value probe is not valid      nothing: it is no expression
     #define FORMER before(1)          nothing, if the header forbids `before`
     #define COUNTER ticks             another name for the variable `ticks`
     #define HERE __LINE__             not implemented: it depends on its place
     #define LIMIT (3 + 4)             a constant: 7
     #define TICK (tick(), 3)          an expression, evaluated at each use

   [declared] is what the headers declare that is not a macro, by name. *)
let macro import declared i (name, cursor) =
  String.Map.find_opt (Probe.value_name i) import.valid
  |> Option.and_then Probe.variable_inside
  |> Option.map (fun probe ->
      let alias =
        Clang.children probe
        |> List.find_map name_it_stands_for
        |> Option.and_then (fun name -> String.Map.find_opt name declared)
      in
      match
        (forbidden_inside import probe, alias, depends_on_place import i)
      with
      | Some uses, _, _ ->
          (name, Modules.Unusable (Macro_with_forbidden { macro = name; uses }))
      | None, Some entry, _ -> (name, entry)
      | None, None, Some reason -> (name, not_implemented name reason)
      | None, None, None -> (
          match macro_constant import i probe with
          | Some value -> (name, constant import cursor name value)
          | None -> (name, macro_expression import i cursor name probe)))

(* Files *)

(* The headers are read again with the probes after them, and [read] is given the
   valid ones. The probes last until it returns.

   Two warnings are errors here, as each means that a macro cannot be used in
   the way that a probe asks about: returning a pointer to a variable of the
   function, as to a compound literal, and `__func__` outside of one. *)
let with_probes configuration ~path headers { readable; unreadable }
    (read : 'probes. 'probes Clang.cursor String.Map.t -> 'a) =
  Trace_core.with_span ~__FILE__ ~__LINE__ "ask about macros" @@ fun _ ->
  let names = List.map (fun (name, _) -> name) readable in
  let unreadable = List.map (fun (name, _) -> name) unreadable in
  let probes =
    List.concat (List.mapi probes_of names)
    @ List.map probe_defined (names @ unreadable)
    @ probes_elsewhere names
  in
  let text =
    C_include.include_lines headers
    ^ Probe.text_macros ^ String.concat "" probes
  in
  match
    Header_parse.with_unit configuration ~path text ~macros:Left_out
      ~warnings:
        [
          "-Wno-everything";
          "-Werror=return-stack-address";
          "-Werror=predefined-identifier-outside-function";
        ] (fun unit_ ->
        let valid =
          Trace_core.with_span ~__FILE__ ~__LINE__ "find valid probes"
          @@ fun _ -> Probe.valid_functions ~path unit_
        in
        read valid)
  with
  | Some result -> result
  | None -> read String.Map.empty

let unusable_macros import { readable; unreadable } =
  let is_valid probe = String.Map.mem probe import.valid in
  let no_expressions =
    readable
    |> List.mapi (fun i (name, _) -> (i, name))
    |> List.filter (fun (i, _) -> not (is_valid (Probe.value_name i)))
    |> List.map (fun (_, name) -> (name, Modules.No_usable_expression))
  in
  no_expressions @ unreadable
  |> List.filter (fun (name, _) -> is_valid (defined_probe name))

(* Every entry of the module. A macro comes after what has its name otherwise,
   and the last of a name counts. So a macro that can be used hides a function
   of the same name, as it does in C, and one that cannot be used does not. *)
let declare import declarations macros =
  let declared = List.concat_map (declaration import) declarations in
  let by_name = String.Map.of_list declared in
  let macros =
    macros |> List.mapi (macro import by_name) |> List.filter_map Fun.id
  in
  let replaces (name, (entry : entry)) =
    match entry with
    | Known _ -> true
    | Unknown | Unusable _ -> not (String.Map.mem name by_name)
  in
  declared @ List.filter replaces macros

(* All but the one at [path], which we made up. *)
let header_files unit_ ~path =
  Clang.files unit_ |> List.filter (fun file -> not (Path.equal file path))

let files_read shared (headers : C_include.t) unit_ ~path =
  {
    included = List.map (header_id shared headers) (Clang.included unit_);
    all = header_files unit_ ~path |> List.map (same_for_every_path shared);
  }

(* The module that [unit_] is, the first reading of the headers. *)
let module_of shared configuration ~path headers ~included unit_ =
  let declarations = Clang.declarations unit_ |> List.filter is_from_file in
  let macros = macros_of unit_ declarations in
  record_macros shared macros;
  with_probes configuration ~path headers macros @@ fun valid ->
  let import =
    {
      shared;
      headers;
      valid;
      structs = Body_id.Set.empty;
      without_body = Body_id.Set.empty;
      types = Interface.empty;
      conflicts = [];
      own_copies = Own_copies.create declarations;
      call_marks = Call_marks.create declarations;
      records = no_known_records ();
      alignments = alignments_of_typedefs declarations;
    }
  in
  let entries =
    Trace_core.with_span ~__FILE__ ~__LINE__ "declare entries" @@ fun _ ->
    declare import declarations macros.readable
  in
  let tags = List.concat_map (tags import) declarations in
  match List.rev import.conflicts with
  | [] ->
      let names =
        Modules.of_headers ~files:included ~tags
          ~unusable_macros:(unusable_macros import macros)
          entries
      in
      let types = import.types and without_body = import.without_body in
      Ok
        {
          headers;
          names;
          types;
          without_body;
          digest =
            Digest.string
              (Marshal.to_string (headers, names, types, without_body) []);
        }
  | conflicts -> Error conflicts

(* The quotes in a header look in the directory of the path that it was found by.
   So a symbolic link to it can include other headers than it does:

     inc/item.h                  #include "size.h"      inc/size.h
     ui/item.h -> ../inc/item.h                         ui/size.h, if it is there

   That would be one header with two meanings. *)
let includes_other_files included =
  Format.asprintf
    "%s includes other files here than by the path of an earlier `#include`"
    (List.map
       (fun header -> Format.asprintf "`%s`" (Symbol.Header_id.text header))
       included
    |> String.concat ", ")

(* What clang read in [unit_] is the module of [headers]. An earlier import can
   have the same files by other names. Then this one is the same module. So a
   `static` variable of a header is one symbol, and the C of a module includes
   the header once. *)
let read_unit shared configuration ~path (headers : C_include.t) unit_ =
  let failed errors = { headers; result = Error errors } in
  match Clang.errors unit_ with
  | _ :: _ as errors -> failed (List.map (Header_parse.describe path) errors)
  | [] -> (
      let { included; all } = files_read shared headers unit_ ~path in
      match Header_lists.find_opt included shared.readings.modules with
      | Some (earlier, imported) when List.equal Path.equal earlier all ->
          imported
      | Some _ -> failed [ includes_other_files included ]
      | None ->
          let result =
            module_of shared configuration ~path headers ~included unit_
          in
          let imported = { headers; result } in
          update shared (fun readings ->
              {
                readings with
                modules =
                  Header_lists.add included (all, imported) readings.modules;
              });
          imported)

(* Reads the headers as one file that does not exist, with only the `#include`
   lines in it. It is in the directory of the file with the import, so that
   clang finds a header there. *)
let read shared configuration (headers : C_include.t) :
    readings Header_cache.reading =
  let path = Path.(headers.directory / "clam-headers.c") in
  let of_unit unit_ =
    let files = header_files unit_ ~path in
    update shared (fun readings ->
        { readings with files = files @ readings.files });
    (read_unit shared configuration ~path headers unit_, files)
  in
  let imported, files =
    Header_parse.with_unit configuration ~path ~macros:Listed ~warnings:[ "-w" ]
      (C_include.include_lines headers)
      of_unit
    |> Option.value
         ~default:
           ({ headers; result = Error [ "clang could not read them" ] }, [])
  in
  update shared (fun readings ->
      {
        readings with
        imported = C_include.Map.add headers imported readings.imported;
      });
  { found = shared.readings; files }

(* A reading that failed is not remembered: the header that was not found can
   be there at the next check. *)
let imported shared configuration headers =
  let read_well readings =
    Result.is_ok (C_include.Map.find headers readings.imported).result
  in
  match C_include.Map.find_opt headers shared.readings.imported with
  | Some imported -> imported
  | None ->
      let readings, position =
        Header_cache.read shared.position { configuration; headers }
          ~keep:read_well (fun () ->
            Trace_core.with_span ~__FILE__ ~__LINE__ "read headers"
              ~data:(fun () ->
                [ ("headers", `String (C_include.include_lines headers)) ])
            @@ fun _ -> read shared configuration headers)
      in
      shared.readings <- readings;
      shared.position <- position;
      C_include.Map.find headers readings.imported

let record_import_place shared importer headers =
  let add earlier =
    match (earlier, importer) with
    | None, _ | Some { importer = Other_module; _ }, Compiled_module ->
        Some { importer; index = shared.imports_read }
    | Some _, (Compiled_module | Other_module) -> earlier
  in
  shared.import_places <- C_include.Map.update headers add shared.import_places;
  shared.imports_read <- shared.imports_read + 1

let import shared configuration importer ~directory names =
  let headers =
    C_include.make ~directory ~defines:configuration.defines names
  in
  let { headers = first; result } = imported shared configuration headers in
  record_import_place shared importer headers;
  (match importer with
  | Compiled_module when not (C_include.Map.mem first shared.compiled_wrote) ->
      shared.compiled_wrote <-
        C_include.Map.add first headers shared.compiled_wrote
  | Compiled_module | Other_module -> ());
  result

let in_reading_order shared entities =
  let rank entity =
    match Entities.find_opt entity shared.readings.read_order with
    | Some rank -> rank
    | None -> failwith "an entity of C that no reading made"
  in
  List.stable_sort (fun a b -> Int.compare (rank a) (rank b)) entities

let as_compiled_module_wrote shared (entity : C_include.entity) =
  C_include.Map.find_opt entity.headers shared.compiled_wrote
  |> Option.fold ~none:entity ~some:(fun headers -> { entity with headers })

let in_order_of_imports shared entities =
  let place ({ headers; _ } : C_include.entity) =
    C_include.Map.find headers shared.import_places
  in
  let compare_places a b =
    match (a.importer, b.importer) with
    | Compiled_module, Other_module -> -1
    | Other_module, Compiled_module -> 1
    | Compiled_module, Compiled_module | Other_module, Other_module ->
        Int.compare a.index b.index
  in
  List.stable_sort (fun a b -> compare_places (place a) (place b)) entities

let struct_in_c shared id : C_include.struct_ option =
  let written =
    Body_id.Map.find_opt id shared.readings.structs_in_c
    |> Option.map (fun ({ written; _ } : struct_in_c) -> written)
  in
  let members () =
    Structs.find_opt id shared.readings.interface.structs
    |> Option.fold ~none:[] ~some:(fun body ->
        Iarray.to_list (Ty.members_of body))
    |> List.filter (fun ({ name; bits; _ } : Ty.member) ->
        Option.is_some name || Option.is_none bits)
    |> List.map (fun ({ name; _ } : Ty.member) -> name)
  in
  if Option.is_some written || Body_id.Map.mem id shared.readings.struct_headers
  then Some { written; members = members () }
  else None

let headers_with_struct shared id ~included =
  let as_written headers =
    C_include.Map.find_opt headers shared.compiled_wrote
    |> Option.value ~default:headers
  in
  let is_included headers = C_include.Set.mem (as_written headers) included in
  let is_own headers = C_include.Map.mem headers shared.compiled_wrote in
  Body_id.Map.find_opt id shared.readings.structs_in_c
  |> Option.and_then (fun { written; defined_in; enums } ->
      let first_read = List.rev defined_in in
      let chosen =
        match List.find_opt is_included first_read with
        | Some _ as headers -> headers
        | None -> (
            match List.find_opt is_own first_read with
            | Some _ as headers -> headers
            | None -> List.find_opt (Fun.const true) first_read)
      in
      Option.map
        (fun headers : C_include.entity ->
          {
            headers = as_written headers;
            use = Type written;
            static = None;
            only_called = None;
            call_warning = None;
            enums;
          })
        chosen)
