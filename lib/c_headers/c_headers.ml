module Body_id = Symbol.Body_id
module Structs = Body_id.Map

(* What makes a declaration the same one in two imports. Each key has one index,
   so equal keys are one symbol.

   `int puts(const char* s);` is [Linked "puts"] in every import, as the linker
   has one `puts`. If two headers declare it differently, that is a conflict.

   A typedef, a constant and an enumerator are no more than what they stand for.
   So `typedef int Id;` in one header and `typedef long Id;` in another have two
   keys and are two types, and no conflict. *)
module Key = struct
  type t =
    | Linked of string  (** a function or a variable *)
    | Evaluated of { name : string; headers : C_include.t }
        (** a macro, or what is not the same in every C file *)
    | Typedef of { name : string; slot : Ty.slot }
    | Constant of { name : string; ty : string; value : string }
    | Tag of string
    | Untagged of { file : Path.t option; offset : int; name : string option }
        (** a struct with no tag, by where it is written. The name is what a
            typedef gives it, as `Size` in [typedef struct { int w; } Size;]. It
            is a part of the key as a macro can declare several in one place. *)
    | Inside of { parent : t; index : int }
        (** a struct with no tag that is written inside [parent], by which of
            the nodes there it is *)

  let compare = Stdlib.compare
end

module Keys = Map.Make (Key)

module Includes = Map.Make (struct
  type t = C_include.t

  let compare = Stdlib.compare
end)

type places = { declared : C_include.place; defined : C_include.place option }

type t = {
  mutable indexes : int Keys.t;  (** of the symbol with each key *)
  mutable next_index : int;
  mutable interface : Interface.t;
  mutable files : Path.t list;
  mutable places : places Symbol.Map.t;
  mutable imported : (Modules.t, string list) result Includes.t;
      (** the result for each list of headers that was read *)
  mutable canonical : Path.t Path.Map.t;
      (** the canonical path of each file that a type with no tag is in *)
}

type configuration = {
  include_paths : Path.t list;
  system_paths : Path.t list;
  defines : string list;
}

let create () =
  {
    indexes = Keys.empty;
    next_index = 0;
    interface = Interface.empty;
    files = [];
    places = Symbol.Map.empty;
    imported = Includes.empty;
    canonical = Path.Map.empty;
  }

let types t = t.interface
let files t = List.sort_uniq Path.compare t.files
let places t = t.places

(* One import *)

type import = {
  shared : t;
  headers : C_include.t;
  valid : Clang.cursor String.Map.t;
      (** the functions of the second reading with no error in them *)
  mutable structs : Body_id.Set.t;  (** the ones this import has given *)
  mutable conflicts : string list;  (** the last one first *)
}

let index import key =
  let shared = import.shared in
  match Keys.find_opt key shared.indexes with
  | Some index -> index
  | None ->
      let index = shared.next_index in
      shared.next_index <- index + 1;
      shared.indexes <- Keys.add key index shared.indexes;
      index

let symbol import key name =
  Symbol.make Symbol.Module_id.c ~index:(index import key) name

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

let round_up n ~multiple = (n + multiple - 1) / multiple * multiple

(* Its members with a name and the anonymous ones. *)
let members_of cursor =
  Clang.children cursor
  |> List.filter (fun child ->
      Clang.kind child = Clang.Field || Clang.is_anonymous_member child)

let rec first_name member =
  match Clang.name member with
  | _ when Clang.is_anonymous_member member ->
      List.find_map first_name (members_of member)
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

let alignment_in ~packing ty =
  let own = Clang.alignment ty in
  Option.fold ~none:own ~some:(Int.min own) packing

(* Whether each member is where our own rules put it, with this `#pragma pack`.

   We write a struct of our own with the same members into the C, so the two
   must have one layout. This works out where each member goes, one after the
   other, and compares that with where clang says it is. In bits:

     struct { char c; int n; }

     no packing     | c |  padding   |       n       |       size 64
                    0   8            32              64

     pack(1)        | c |       n       |                    size 40
                    0   8               40

   With an attribute that aligns `n` to 16 bytes it is at 128, which no packing
   gives. We cannot write such a struct, so it is only usable behind a pointer.

   [place] adds one member. [stop] is where the members so far end, [alignment]
   is the largest of theirs, and [agrees] is whether clang has agreed so far. A
   member of a union starts at 0. *)
let has_layout cursor members ~packing =
  let whole = Clang.type_ cursor in
  let is_union = Clang.kind cursor = Union in
  let alignment_of ty = 8 * alignment_in ~packing ty in
  (* In bits, as [stop] is. *)
  let place (stop, alignment, agrees) member =
    let ty = Clang.type_ member in
    let own = alignment_of ty in
    let size = 8 * Clang.size ty in
    let aligned = round_up stop ~multiple:own in
    let crosses width = stop / size <> (stop + width - 1) / size in
    let start, width =
      match (Clang.bit_width member, packing) with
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
      Option.is_some (Clang.bit_width member)
      && String.equal (Clang.name member) ""
    in
    ( Int.max stop (start + width),
      (if is_padding then alignment else Int.max alignment own),
      agrees && offset_in whole member = Some start )
  in
  let stop, alignment, agrees = List.fold ~init:(0, 8, true) place members in
  agrees
  && 8 * Clang.alignment whole = alignment
  && 8 * Clang.size whole = round_up stop ~multiple:alignment

(* The packing that puts each member where C does, if one does. *)
let packing_of cursor members =
  [ None; Some 1; Some 2; Some 4; Some 8 ]
  |> List.find_opt (fun packing -> has_layout cursor members ~packing)

let enumerators_of enum =
  Clang.children enum
  |> List.filter (fun child -> Clang.kind child = Clang.Enumerator)

(* An enum of C's is the integer that the C compiler has it be: unsigned if it
   has no negative enumerator and no type is written. *)
let integer_of_enum cursor =
  let enum = Clang.definition cursor |> Option.value ~default:cursor in
  match (Clang.shape (Clang.enum_type enum), enumerators_of enum) with
  | Integer ty, _ :: _ -> Some ty
  | _ -> None

(* An enumerator can have another type than the enum: `int` if no type is
   written and `int` has the value of each. *)
let integer_of_enumerator child ~enum_type =
  match Clang.shape (Clang.type_ child) with Integer ty -> ty | _ -> enum_type

type members = { members : Clang.cursor list; packing : int option }

let is_record cursor =
  match Clang.kind cursor with Struct | Union -> true | _ -> false

(* What of a type is not implemented, as C writes it, or [None] if all of it is.
   For `_Complex double*` this is the `_Complex double` in it, which the error
   then names. *)
let rec unsupported position ty =
  let this = Some (Clang.text ty) in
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

(* C has an array or a function there be a pointer to it: `int f(int numbers[])`
   takes an `int*`. *)
and unsupported_parameter position ty =
  match Clang.shape ty with
  | Array { element; _ } | Unsized_array element -> unsupported Pointee element
  | Function_type -> unsupported Pointee ty
  | Void | Bool | Integer _ | Floating _ | Pointer _ | Record _ | Enumeration _
  | Invalid | Unknown_shape ->
      unsupported position ty

(* The members of a struct or a union and its packing, if it can be used in
   full. *)
and complete cursor =
  match Clang.definition cursor with
  | Some cursor when is_record cursor -> (
      let is_plain member =
        (Option.is_some (Clang.bit_width member)
        || Clang.is_anonymous_member member
        || not (String.equal (Clang.name member) ""))
        && Option.is_none (unsupported Value (Clang.type_ member))
      in
      match members_of cursor with
      | _ :: _ as members when List.for_all is_plain members ->
          packing_of cursor members
          |> Option.map (fun packing -> { members; packing })
      | _ -> None)
  | Some _ | None -> None

(* As C writes it: `struct s`, or the name that a typedef gives one with no
   tag. *)
let written_name cursor =
  if Clang.is_anonymous cursor then None
  else Some (Clang.text (Clang.type_ cursor))

let has_tag cursor =
  written_name cursor |> Option.exists (fun name -> String.contains name ' ')

(* A header can be read by several paths. One of our own is in no file. *)
let same_for_every_path { shared; _ } file =
  match Path.Map.find_opt file shared.canonical with
  | Some canonical -> canonical
  | None ->
      let canonical = if Fs.exists file then Fs.canonicalize file else file in
      shared.canonical <- Path.Map.add file canonical shared.canonical;
      canonical

(* For the structs of

     struct shape { struct { int x; } corner; };
     typedef struct { int w; } Size;

   `struct shape` is [Tag "shape"], the one of `corner` is [Inside] that, and
   `Size` is [Untagged], by its place in the file. *)
let rec record_key import cursor : Key.t =
  let parent = Clang.parent cursor in
  match Clang.kind parent with
  | _ when has_tag cursor -> Tag (Clang.name cursor)
  | Struct | Union ->
      let index =
        Clang.children parent
        |> List.find_index (Clang.equal cursor)
        |> Option.get
      in
      Inside { parent = record_key import parent; index }
  | _ ->
      let { Clang.file; offset; _ } = Clang.place cursor in
      let file = Option.map (same_for_every_path import) file in
      Untagged { file; offset; name = written_name cursor }

let same_bits (a : Ty.bits) (b : Ty.bits) =
  a.width = b.width && Ty.agrees a.laid_out_as b.laid_out_as

let same_member_list (a : Ty.member list) (b : Ty.member list) =
  List.compare_lengths a b = 0
  && List.for_all2
       (fun (a : Ty.member) (b : Ty.member) ->
         Option.equal String.equal a.name b.name
         && Ty.slots_agree a.slot b.slot
         && Option.equal same_bits a.bits b.bits)
       a b

let same_members (a : Ty.members) (b : Ty.members) =
  Option.equal Int.equal a.packing b.packing
  && same_member_list a.members b.members

let same_body (a : Ty.body) (b : Ty.body) =
  match (a, b) with
  | Members a, Members b | Alternatives a, Alternatives b -> same_members a b
  | Members _, Alternatives _ | Alternatives _, Members _ -> false
  | Cases _, _ | _, Cases _ -> failwith "an enum union of C's"

let add_body import id body =
  let interface = import.shared.interface in
  import.shared.interface <-
    { interface with structs = Structs.add id body interface.structs }

let qualifiers ty : Ty.qualifiers =
  {
    access =
      {
        constness = (if Clang.is_const ty then Const else Mutable);
        volatility = (if Clang.is_volatile ty then Volatile else Stable);
      };
    aliasing = (if Clang.is_restrict ty then Restrict else May_alias);
  }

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
  Ty.qualify (qualifiers ty) unqualified

and signature import ty : Ty.signature =
  let { Clang.result; params; is_variadic } = Clang.signature ty in
  {
    params = List.map (parameter import) params;
    result = Ty.drop_outer_restrict (slot import result).ty;
    is_variadic;
  }

and parameter import ty : Ty.t =
  match Clang.shape ty with
  | Array { element; _ } | Unsized_array element ->
      let element = slot import element |> Ty.inside (qualifiers ty).access in
      Optional (Ty.pointer_to element |> Ty.drop_outer_restrict)
  | Function_type -> Optional (Ty.pointer_to (slot import ty))
  | Void | Bool | Integer _ | Floating _ | Pointer _ | Record _ | Enumeration _
  | Invalid | Unknown_shape ->
      Ty.drop_outer_restrict (slot import ty).ty

(* The struct or union at [cursor], with its body added to what is known if this
   is the first time that this import meets it. One that cannot be used in full
   has no body, unless another import gives it one. *)
and record import cursor : Ty.t =
  let definition = Clang.definition cursor |> Option.value ~default:cursor in
  let start = index import (record_key import definition) in
  let name = written_name definition in
  let id = Body_id.make Symbol.Module_id.c Interface ~start ~name in
  if not (Body_id.Set.mem id import.structs) then
    complete cursor
    |> Option.iter (fun members ->
        import.structs <- Body_id.Set.add id import.structs;
        define import id (Clang.kind definition) members);
  match Clang.kind definition with Union -> Union id | _ -> Struct id

(* Adds the body of a struct. Its [id] is known before its members are read, as
   they can point to it: `struct node { struct node* next; };`. *)
and define import id kind { members; packing } =
  let member cursor : Ty.member =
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
      is_unaligned = alignment_in ~packing ty < Clang.alignment ty;
    }
  in
  let members = List.map member members in
  let body : Ty.body =
    match kind with
    | Clang.Union -> Alternatives { members; packing }
    | _ -> Members { members; packing }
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
  | Expression a, Expression b ->
      a.gives = b.gives && Ty.slots_agree a.slot b.slot
  | (Function _ | Variable _ | Constant _ | Expression _), _ -> false

let add_value import symbol kind linkage =
  let interface = import.shared.interface in
  match Symbol.Map.find_opt symbol interface.values with
  | Some earlier when not (agree earlier.kind kind) ->
      conflict import (Symbol.name symbol)
  | Some _ -> ()
  | None ->
      let value : Interface.value = { kind; linkage } in
      let values = Symbol.Map.add symbol value interface.values in
      import.shared.interface <- { interface with values }

let place_of cursor : C_include.place option =
  let { Clang.file; offset; _ } = Clang.place cursor in
  Option.map (fun file : C_include.place -> { file; offset }) file

(* The first declaration counts, and a definition from any import. *)
let record_place import symbol cursor =
  let shared = import.shared in
  let defined = Clang.definition cursor |> Option.and_then place_of in
  let places =
    match Symbol.Map.find_opt symbol shared.places with
    | Some ({ defined = None; _ } as earlier) -> Some { earlier with defined }
    | Some { defined = Some _; _ } as earlier -> earlier
    | None ->
        place_of cursor |> Option.map (fun declared -> { declared; defined })
  in
  places
  |> Option.iter (fun places ->
      shared.places <- Symbol.Map.add symbol places shared.places)

(* Functions and variables. The C that uses one includes its headers. *)

(* Whether each C file has its own. A `static` function can use a macro, so its
   meaning can differ for each list of headers that it is read after. *)
let is_internal cursor = Clang.linkage cursor = Internal

let static_place cursor =
  if is_internal cursor then
    match place_of cursor with
    | Some _ as place -> place
    | None -> failwith "a static definition that is in no file"
  else None

let declared import cursor name ~params : C_include.entity =
  {
    headers = import.headers;
    name;
    params;
    meaning =
      (match static_place cursor with
      | Some place -> Static_at place
      | None -> One_in_program);
  }

let from_header import cursor name ~params kind =
  let key : Key.t =
    if is_internal cursor then Evaluated { name; headers = import.headers }
    else Linked name
  in
  let symbol = symbol import key name in
  add_value import symbol kind (C_header (declared import cursor name ~params));
  record_place import symbol cursor;
  symbol

let function_ import cursor name =
  let ty = Clang.type_ cursor in
  match unsupported_in_signature ~result:Result ~parameter:Value ty with
  | Some text -> uses_type name text
  | None ->
      let params = List.map Clang.text (Clang.signature ty).params in
      Function (signature import ty)
      |> from_header import cursor name ~params
      |> known Function

(* A `_Thread_local` variable is an expression that is evaluated at each use, as
   its address is not a constant. *)
let variable import cursor name =
  let ty = Clang.type_ cursor in
  match unsupported Value ty with
  | Some text -> uses_type name text
  | None ->
      let slot = slot import ty in
      let kind : Interface.kind =
        if Clang.is_thread_local cursor then Expression { slot; gives = Place }
        else Variable slot
      in
      from_header import cursor name ~params:[] kind |> known Variable

let type_entry import cursor name ty : entry =
  match unsupported Pointee ty with
  | Some text -> uses_type name text
  | None ->
      let slot = slot import ty in
      let symbol = symbol import (Typedef { name; slot }) name in
      let interface = import.shared.interface in
      let types = Symbol.Map.add symbol slot interface.types in
      import.shared.interface <- { interface with types };
      record_place import symbol cursor;
      known Type symbol

let typedef import cursor name =
  type_entry import cursor name (Clang.underlying cursor)

let constant_key name : Interface.constant -> Key.t = function
  | Integer_constant { ty; value } ->
      let ty = Format.asprintf "%a" Integer.pp ty in
      Constant { name; ty; value = Z.to_string value }
  | Floating_constant { ty; value } ->
      let ty = Format.asprintf "%a" Floating.pp ty in
      Constant
        { name; ty; value = Format.asprintf "%a" Floating.pp_value value }
  | C_string { units; _ } ->
      let value = units |> List.map string_of_int |> String.concat " " in
      Constant { name; ty = "string"; value }
  | Null -> Constant { name; ty = "nullptr"; value = "" }
  | Enumerator _ -> failwith "an enumerator of C's with a type of its own"

let constant import cursor name constant =
  let symbol = symbol import (constant_key name constant) name in
  add_value import symbol (Constant constant) C_symbol;
  record_place import symbol cursor;
  known Constant symbol

let enumerators import enum =
  let integer = integer_of_enum enum in
  let entry child =
    let name = Clang.name child in
    match integer with
    | Some enum_type ->
        let ty = integer_of_enumerator child ~enum_type in
        let value = Clang.enumerator_value ~enum child in
        (name, constant import child name (Integer_constant { ty; value }))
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
  | Enumerator | Field | Macro | Reference | Type_reference | Wrapper
  | Asm_label | String_literal | Other ->
      []

(* Tags. The name of the entry is as C writes it, so that it is not a
   typedef's. *)

let tag import cursor kind : Modules.tag =
  let ty = Clang.type_ cursor in
  { kind; entry = type_entry import cursor (Clang.text ty) ty }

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
  | Type_reference | Wrapper | Asm_label | String_literal | Other ->
      []

(* Macros

   C does not say what type a macro has, or whether it is an expression at all.
   So we ask clang: we write a few lines of C that use the macro, have clang
   read them after the headers, and look at what became of each. Such a line is
   called a probe. No probe is ever compiled or run.

   For `#define TICK (tick(), 3)`, the first probe and the tree that clang makes
   of it are

     void clam_value_0(void) { __auto_type value = (TICK); }

     FunctionDecl  clam_value_0
       VarDecl     value    : int          its type is that of the macro,
         ParenExpr                         and clang works out its value: 3
           BinaryOperator  ,
             CallExpr      tick
             IntegerLiteral

   But `TICK` is no constant: `tick()` has to be called. The second probe shows
   that, as clang rejects it:

     void clam_constant_0(void) { static __auto_type value = (TICK); }

     error: initializer element is not a compile-time constant

   So most probes answer a question by being valid or not. [macro] puts the
   answers together. The number is that of the macro in the list of all. *)

let value_probe = Format.asprintf "clam_value_%d"
let constant_probe = Format.asprintf "clam_constant_%d"
let null_probe = Format.asprintf "clam_null_%d"
let place_probe = Format.asprintf "clam_place_%d"
let result_probe = Format.asprintf "clam_result_%d"
let text_probe = Format.asprintf "clam_text_%d"
let outside_probe = Format.asprintf "clam_outside_%d"
let elsewhere_probe = Format.asprintf "clam_elsewhere_%d"

(* `CLAM_TEXT_OF(M)` is the expansion of `M` as a string literal. The arguments
   of the first are expanded before the second makes them text: with only the
   second, it would be the text "M". *)
let text_macros =
  {|#define CLAM_TEXT_OF(...) CLAM_TEXT(__VA_ARGS__)
#define CLAM_TEXT(...) #__VA_ARGS__
|}

let probe_text =
  Format.asprintf "void %s(void) { __auto_type text = CLAM_TEXT_OF(%s); }\n"

(* The probes of a macro that can be an expression. Each is one line, so that
   the line of an error says which probe it is in. In order, they ask:

   - value: Is it an expression? And if so, of what type and value? The variable
     is in a function, where its initializer need not be constant.
   - constant: Is it a constant? The initializer of a `static` has to be one, so
     what has an effect is an error.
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
    Format.asprintf "void %s(void) { __auto_type value = (%s); }\n"
      (value_probe i) name;
    Format.asprintf "void %s(void) { static __auto_type value = (%s); }\n"
      (constant_probe i) name;
    Format.asprintf "void %s(void) { _Generic(1 ? (%s) : (int*)0, int*: 0); }\n"
      (null_probe i) name;
    Format.asprintf "typeof((%s))* %s(void) { return &(%s); }\n" name
      (place_probe i) name;
    Format.asprintf "typeof(((void)0, (%s))) %s(void) { return (%s); }\n" name
      (result_probe i) name;
    probe_text (text_probe i) name;
    Format.asprintf "void %s(typeof((%s))* value);\n" (outside_probe i) name;
  ]

(* The expansions again, on other lines and as if in another file. A macro with
   `__LINE__` in it expands to another number here than in its text probe. *)
let probes_elsewhere names =
  "#line 1 \"clam-elsewhere.c\"\n"
  :: List.mapi (fun i name -> probe_text (elsewhere_probe i) name) names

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

type macros = {
  readable : (string * Clang.cursor) list;  (** those that have probes *)
  unreadable : (string * Modules.unusable_macro) list;
}

(* The last definition of each, by name. `#define BEGIN {` is not readable: the
   bracket that it opens in a probe would take in all the probes after it. *)
let macros_of unit_ declarations =
  let macros =
    declarations
    |> List.filter (fun cursor ->
        Clang.kind cursor = Clang.Macro && is_from_file cursor)
    |> List.map (fun cursor -> (Clang.name cursor, cursor))
    |> List.to_seq |> String.Map.of_seq
  in
  let unbalanced = unbalanced (String.Map.map (Clang.tokens unit_) macros) in
  let readable, unreadable =
    String.Map.bindings macros
    |> List.partition_map (fun (name, cursor) ->
        if Clang.is_function_like cursor then
          Either.Right (name, Modules.Has_parameters)
        else if String.Set.mem name unbalanced then
          Right (name, No_usable_expression)
        else Left (name, cursor))
  in
  { readable; unreadable }

(* The declaration that an initializer is only the name of: `ticks` for the
   macro `#define COUNTER ticks`, and [None] for `(ticks + 1)`. *)
let rec name_it_stands_for cursor =
  match (Clang.kind cursor, Clang.children cursor) with
  | Reference, _ -> Some (Clang.name (Clang.referenced cursor))
  | Wrapper, [ inner ] -> name_it_stands_for inner
  | _ -> None

(* The first variable that is declared in a function. *)
let rec variable_inside cursor =
  match Clang.kind cursor with
  | Variable -> Some cursor
  | _ -> List.find_map variable_inside (Clang.children cursor)

let rec string_inside cursor =
  match (Clang.kind cursor, Clang.children cursor) with
  | String_literal, _ -> Some cursor
  | Wrapper, [ inner ] -> string_inside inner
  | _ -> None

let text_inside cursor =
  variable_inside cursor
  |> Option.and_then (fun variable ->
      List.find_map string_inside (Clang.children variable))

(* The bytes of a string literal as clang writes it, with its quotes. Each
   escape there is a letter or three octal digits: ["\"a\\n\\001\""] gives
   97, 10 and 1. *)
let units_written text =
  let digit c = Char.code c - Char.code '0' in
  let rec units = function
    | [] -> []
    | '\\' :: ('0' .. '3' as a) :: b :: c :: rest ->
        ((64 * digit a) + (8 * digit b) + digit c) :: units rest
    | '\\' :: escaped :: rest ->
        let unit_ =
          match escaped with
          | 'a' -> '\007'
          | 'b' -> '\b'
          | 'f' -> '\012'
          | 'n' -> '\n'
          | 'r' -> '\r'
          | 't' -> '\t'
          | 'v' -> '\011'
          | '\\' | '"' -> escaped
          | _ -> failwith "an escape that clang does not write"
        in
        Char.code unit_ :: units rest
    | c :: rest -> Char.code c :: units rest
  in
  String.sub text 1 (String.length text - 2)
  |> String.to_seq |> List.of_seq |> units

let c_string cursor : Interface.constant option =
  match Clang.shape (Clang.type_ cursor) with
  | Array { element; _ } -> (
      match Clang.shape element with
      | Integer (Plain_char _ as element) ->
          Some (C_string { element; units = units_written (Clang.name cursor) })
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
      |> Option.map (fun value -> Interface.Floating_constant { ty; value })
  | Pointer pointee when Clang.shape pointee = Void && is_null () -> Some Null
  | Unknown_shape when is_null () -> Some Null
  | _ ->
      Clang.children probe
      |> List.find_map string_inside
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

let text_of_probe probe valid =
  String.Map.find_opt probe valid
  |> Option.and_then text_inside
  |> Option.map (fun literal ->
      Clang.name literal |> units_written |> List.map Char.chr |> List.to_seq
      |> String.of_seq)

let expansion import i = text_of_probe (text_probe i) import.valid

(* Why a macro cannot be evaluated here for the place that uses it: `__LINE__`
   is another number there, and `__func__` another name. *)
let depends_on_place import i =
  if not (String.Map.mem (outside_probe i) import.valid) then
    Some "which has a meaning only inside a C function"
  else if
    not
      (Option.equal String.equal (expansion import i)
         (text_of_probe (elsewhere_probe i) import.valid))
  then Some "whose value depends on where it is used"
  else None

let is_function_or_variable cursor =
  match Clang.kind cursor with Function | Variable -> true | _ -> false

(* The declaration of each name in an expression, a body or a type. *)
let rec references cursor =
  let inside = List.concat_map references (Clang.children cursor) in
  match Clang.kind cursor with
  | Reference | Type_reference -> Clang.referenced cursor :: inside
  | _ -> inside

(* The `static` functions and variables that an expression names, each with
   where it is. For `(tick(), 3)` that is `tick`, if it is `static`.
   {!check_compatible} checks that they are still the same ones after other
   headers. *)
let internal_uses cursor =
  references cursor
  |> List.filter is_function_or_variable
  |> List.filter_map (fun referenced ->
      static_place referenced
      |> Option.map (fun place -> (Clang.name referenced, place)))

(* The entry of a macro that is evaluated at each use: a place if it has an
   address, and otherwise a value, if a function could return it. *)
let macro_expression import i cursor name probe =
  let expression text ty gives =
    match unsupported Value ty with
    | Some text -> uses_type name text
    | None ->
        let symbol =
          symbol import (Evaluated { name; headers = import.headers }) name
        in
        Expression { slot = slot import ty; gives }
        |> Fun.flip (add_value import symbol)
             (C_header
                {
                  headers = import.headers;
                  name;
                  params = [];
                  meaning = Expands_to { text; uses = internal_uses probe };
                });
        record_place import symbol cursor;
        known Variable symbol
  in
  match (expansion import i, place_type import i) with
  | Some text, Some ty -> expression text ty Place
  | Some text, None when String.Map.mem (result_probe i) import.valid ->
      expression text (Clang.type_ probe) Value
  | _, None | None, Some _ ->
      not_implemented name "whose value a function cannot return"

(* What the macro with number [i] becomes, by the first of these that fits:

     its value probe is not valid      nothing: it is no expression
     #define COUNTER ticks             another name for the variable `ticks`
     #define HERE __LINE__             not implemented: it depends on its place
     #define LIMIT (3 + 4)             a constant: 7
     #define TICK (tick(), 3)          an expression, evaluated at each use

   [declared] is what the headers declare that is not a macro, by name. *)
let macro import declared i (name, cursor) =
  String.Map.find_opt (value_probe i) import.valid
  |> Option.and_then variable_inside
  |> Option.map (fun probe ->
      let alias =
        Clang.children probe
        |> List.find_map name_it_stands_for
        |> Option.and_then (fun name -> String.Map.find_opt name declared)
      in
      match (alias, depends_on_place import i) with
      | Some entry, _ -> (name, entry)
      | None, Some reason -> (name, not_implemented name reason)
      | None, None -> (
          match macro_constant import i probe with
          | Some value -> (name, constant import cursor name value)
          | None -> (name, macro_expression import i cursor name probe)))

(* Files *)

(* An error for people, as `tools.h:2: "UNIT is already defined"`. One in the
   file at [path], which we made up, has no place that means something to
   them. *)
let describe path ({ message; place } : Clang.error) =
  match place.file with
  | Some file when not (Path.equal file path) ->
      Format.asprintf "%a:%d: %s" Path.pp file place.line message
  | Some _ | None -> message

let parse ?others { include_paths; system_paths; defines = _ } ~warnings ~path
    text =
  let each flag =
    List.concat_map (fun directory -> [ flag; Path.to_string directory ])
  in
  let args =
    C_include.dialect
    @ [ "-xc"; "-nostdinc"; "-ferror-limit=0" ]
    @ warnings @ each "-I" include_paths
    @ each "-isystem" system_paths
  in
  Clang.parse ?others ~args ~path text

(* The functions of the file at [path] with no error in them, by name. These are
   the probes that are valid, as each is a function on a line of its own. *)
module Lines = Set.Make (Int)

let valid_functions ~path unit_ =
  let wrong_lines =
    Clang.errors unit_
    |> List.filter_map (fun ({ place; _ } : Clang.error) ->
        if place.file = Some path then Some place.line else None)
    |> Lines.of_list
  in
  Clang.declarations unit_
  |> List.filter (fun cursor ->
      Clang.kind cursor = Clang.Function
      && (Clang.place cursor).file = Some path
      && not (Lines.mem (Clang.place cursor).line wrong_lines))
  |> List.map (fun cursor -> (Clang.name cursor, cursor))
  |> List.to_seq |> String.Map.of_seq

(* The headers are read again with the probes after them. The result is the
   valid probes.

   Two warnings are errors here, as each means that a macro cannot be used in
   the way that a probe asks about: returning a pointer to a variable of the
   function, as to a compound literal, and `__func__` outside of one. *)
let second_reading configuration ~path headers { readable; unreadable } =
  let names = List.map (fun (name, _) -> name) readable in
  let unreadable = List.map (fun (name, _) -> name) unreadable in
  let probes =
    List.concat (List.mapi probes_of names)
    @ List.map probe_defined (names @ unreadable)
    @ probes_elsewhere names
  in
  C_include.include_lines headers ^ text_macros ^ String.concat "" probes
  |> parse configuration ~path
       ~warnings:
         [
           "-Wno-everything";
           "-Werror=return-stack-address";
           "-Werror=predefined-identifier-outside-function";
         ]
  |> Option.fold ~none:String.Map.empty ~some:(valid_functions ~path)

let unusable_macros import { readable; unreadable } =
  let is_valid probe = String.Map.mem probe import.valid in
  let no_expressions =
    readable
    |> List.mapi (fun i (name, _) -> (i, name))
    |> List.filter (fun (i, _) -> not (is_valid (value_probe i)))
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
    | Unknown | Not_implemented _ -> not (String.Map.mem name by_name)
  in
  declared @ List.filter replaces macros

(* Reads the headers as one file that does not exist, with only the `#include`
   lines in it. It is in the directory of the file with the import, so that
   clang finds a header there. *)
let read shared configuration (headers : C_include.t) =
  let path = Path.(headers.directory / "clam-headers.c") in
  match
    C_include.include_lines headers
    |> parse configuration ~path ~warnings:[ "-w" ]
  with
  | None -> Error [ "clang could not read them" ]
  | Some unit_ -> (
      let is_header file = not (Path.equal file path) in
      shared.files <- List.filter is_header (Clang.files unit_) @ shared.files;
      match Clang.errors unit_ with
      | _ :: _ as errors -> Error (List.map (describe path) errors)
      | [] -> (
          let declarations =
            Clang.declarations unit_ |> List.filter is_from_file
          in
          let macros = macros_of unit_ declarations in
          let valid = second_reading configuration ~path headers macros in
          let import =
            {
              shared;
              headers;
              valid;
              structs = Body_id.Set.empty;
              conflicts = [];
            }
          in
          let entries = declare import declarations macros.readable in
          let tags = List.concat_map (tags import) declarations in
          match List.rev import.conflicts with
          | [] ->
              Ok
                (Modules.of_headers ~files:(Clang.included unit_) ~tags
                   ~unusable_macros:(unusable_macros import macros)
                   entries)
          | conflicts -> Error conflicts))

let import shared configuration ~directory names =
  let headers : C_include.t =
    { directory; names; defines = configuration.defines }
  in
  match Includes.find_opt headers shared.imported with
  | Some result -> result
  | None ->
      let result = read shared configuration headers in
      shared.imported <- Includes.add headers result shared.imported;
      result

(* Several imports in one C file *)

let same_place ~root (own : C_include.place) (combined : C_include.place) =
  own.offset = combined.offset
  && (Path.equal own.file combined.file
     || Path.equal (Path.join root own.file) combined.file)

(* What the macros among them expand to after the headers of every import. *)
let probe_expansions entities =
  List.mapi
    (fun i ({ name; meaning; _ } : C_include.entity) ->
      match meaning with
      | Expands_to _ -> probe_text (text_probe i) name
      | One_in_program | Static_at _ -> "")
    entities
  |> String.concat ""

let is_tag cursor =
  match Clang.kind cursor with Struct | Union | Enum -> true | _ -> false

(* The definitions that a body or a type uses and that can differ for each list
   of headers. The value of an enumerator is in its enum, and a typedef is
   printed without the members of a struct with no tag that it names. *)
let internal_definitions cursor =
  references cursor
  |> List.concat_map (fun referenced ->
      match Clang.kind referenced with
      | (Function | Variable) when is_internal referenced -> [ referenced ]
      | Enumerator -> [ Clang.parent referenced ]
      | Struct | Union | Enum -> [ referenced ]
      | Typedef -> referenced :: List.filter is_tag (Clang.children referenced)
      | _ -> [])

module Texts = Set.Make (String)

let is_incomplete_type cursor =
  is_tag cursor && Option.is_none (Clang.definition cursor)

(* Whether each pair is written the same once its macros are replaced, and so is
   all that it uses. [compared] is the text of the pairs before: a function can
   call itself. A type that [a] is without can be completed by another header, but
   nothing there can depend on it. *)
let rec same_definitions ?(compared = Texts.empty) = function
  | [] -> true
  | (a, _) :: rest when is_incomplete_type a -> same_definitions ~compared rest
  | (a, b) :: rest ->
      let define cursor =
        Clang.definition cursor |> Option.value ~default:cursor
      in
      let a = define a and b = define b in
      let text = Clang.source a in
      String.equal text (Clang.source b)
      &&
      if Texts.mem text compared then same_definitions ~compared rest
      else
        let used_by_a = internal_definitions a in
        let used_by_b = internal_definitions b in
        List.compare_lengths used_by_a used_by_b = 0
        && same_definitions ~compared:(Texts.add text compared)
             (List.combine used_by_a used_by_b @ rest)

(* The functions and variables that some headers declare. *)
let values_by_name unit_ =
  Clang.declarations unit_
  |> List.filter is_function_or_variable
  |> List.fold ~init:String.Map.empty (fun found cursor ->
      String.Map.add_to_list (Clang.name cursor) cursor found)

let find_at ~root values (name, place) =
  String.Map.find_opt name values
  |> Option.value ~default:[]
  |> List.find_opt (fun cursor ->
      Option.exists (same_place ~root place) (place_of cursor))

(* The `static` functions and variables that it needs. *)
let statics_of ({ name; meaning; _ } : C_include.entity) =
  match meaning with
  | One_in_program -> []
  | Static_at place -> [ (name, place) ]
  | Expands_to { uses; _ } -> uses

(* What each import with a `static` that is used declares by itself. It is read
   from the root, as all of them together are, for `__FILE__` to be the same. *)
let values_alone configuration ~root ~path entities =
  List.filter (fun entity -> not (List.is_empty (statics_of entity))) entities
  |> C_include.imports
  |> List.filter_map (fun headers ->
      C_include.include_all ~root [ headers ]
      |> parse configuration ~path ~warnings:[ "-w" ]
      |> Option.map (fun unit_ -> (headers, values_by_name unit_)))
  |> List.to_seq |> Includes.of_seq

(* What is not the same any more when the headers of all imports are in one
   file. [unit_] is that file. Say two headers have the same guard by mistake:

     // one.h                            // two.h
     #ifndef AREA                        #ifndef AREA
     #define AREA                        #define AREA
     static int area(void) {             static int area(void) {
         return 1;                           return 2;
     }                                   }
     #endif                              #endif

   A module that includes both and calls the one of `two.h` would get the one of
   `one.h`. So a `static` function has to be defined at the same place as when
   its import was read alone.

   It also has to mean the same there. After a header with `#define SIZE 7`,

     #ifndef SIZE
     #define SIZE 4
     #endif
     static int room(void) { return SIZE; }

   is `return 7;`. [same_definitions] finds that.

   A macro must have the same expansion, and each `static` function or variable
   in that has to be at the same place too. *)
let changed configuration ~root ~path unit_ (entities : C_include.entity list) =
  let valid = valid_functions ~path unit_ in
  let together = values_by_name unit_ in
  let alone = values_alone configuration ~root ~path entities in
  let is_same_static headers static =
    let find values = find_at ~root values static in
    match
      (Includes.find_opt headers alone |> Option.and_then find, find together)
    with
    | Some own, Some combined -> same_definitions [ (own, combined) ]
    | None, _ | _, None -> false
  in
  let is_same_expansion i ({ meaning; _ } : C_include.entity) =
    match meaning with
    | One_in_program | Static_at _ -> true
    | Expands_to { text; _ } ->
        text_of_probe (text_probe i) valid
        |> Option.equal String.equal (Some text)
  in
  let is_changed i (entity : C_include.entity) =
    not
      (is_same_expansion i entity
      && List.for_all (is_same_static entity.headers) (statics_of entity))
  in
  List.filteri is_changed entities
  |> List.map (fun ({ name; _ } : C_include.entity) ->
      Format.asprintf "`%s` is defined differently after the other headers" name)

(* The error with the path of its file from [root], if it is below that. *)
let from_root ~root ({ place; _ } as error : Clang.error) : Clang.error =
  let shown file =
    Path.strip_prefix ~prefix:root file |> Option.value ~default:file
  in
  { error with place = { place with file = Option.map shown place.file } }

let check_compatible configuration ~root entities =
  match C_include.imports entities with
  | [] | [ _ ] -> Ok ()
  | imports -> (
      let name = Path.of_string "clam-headers.c" in
      let path = Path.join root name in
      match
        C_include.include_all ~root imports
        ^ text_macros ^ probe_expansions entities
        |> parse configuration ~path ~warnings:[ "-w" ]
      with
      | None -> Error [ "clang could not read them" ]
      | Some unit_ -> (
          match Clang.errors unit_ with
          | _ :: _ as errors ->
              Error
                (List.map (fun e -> from_root ~root e |> describe name) errors)
          | [] -> (
              match changed configuration ~root ~path unit_ entities with
              | [] -> Ok ()
              | changed -> Error changed)))
