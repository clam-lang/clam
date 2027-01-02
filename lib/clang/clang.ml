open Ctypes
module F = C.Functions
module T = C.Types

type 'unit cursor = T.cursor structure
type 'unit ty = T.ty structure
type 'unit unit_ = unit ptr

(* The text of a string of libclang's, which is freed. *)
let taken string =
  let text = F.c_string string in
  F.dispose_string string;
  text

let is_set flag = Unsigned.UInt.to_int flag <> 0

(* Units *)

let index = lazy (F.create_index 0 0)

(* [text] as a C string, for clang to read.

   [CArray.of_string] makes one too, but with a loop in OCaml that sets one
   character at a time. The C that we make can be large: a chain of 2000 `? :` is
   80 MB of it, and the loop takes about 1 s for that. This conversion of `ctypes`
   copies it all at once, in C. *)
let c_string_of text = coerce string (ptr char) text

let unsaved ~name ~contents ~length =
  let file = make T.unsaved in
  setf file T.unsaved_name name;
  setf file T.unsaved_contents contents;
  setf file T.unsaved_length (Unsigned.ULong.of_int length);
  file

type macros = Listed | Left_out

let with_unit ?(others = []) ~macros ~args ~path text
    (read : 'unit. 'unit unit_ -> 'a) =
  let files = (path, text) :: others in
  let options =
    match macros with
    | Listed -> T.detailed_record lor T.attributed_types
    | Left_out -> T.attributed_types
  in
  let args = List.map CArray.of_string args in
  let starts = CArray.of_list (ptr char) (List.map CArray.start args) in
  let copies =
    List.map
      (fun (path, text) ->
        (c_string_of (Path.to_string path), c_string_of text))
      files
  in
  let unsaved =
    List.map2
      (fun (name, contents) (_, text) ->
        unsaved ~name ~contents ~length:(String.length text))
      copies files
    |> CArray.of_list T.unsaved
  in
  let unit_ =
    Trace_core.with_span ~__FILE__ ~__LINE__ "clang parse" ~data:(fun () ->
        [ ("file", `String (Path.to_string path)) ])
    @@ fun _ ->
    F.parse (Lazy.force index) (Path.to_string path) (CArray.start starts)
      (CArray.length starts) (CArray.start unsaved)
      (Unsigned.UInt.of_int (CArray.length unsaved))
      (Unsigned.UInt.of_int options)
  in
  (* C has only had the addresses of these. This use of them after the call
     keeps the garbage collector from freeing them during it. *)
  ignore (Sys.opaque_identity (args, starts, copies, unsaved));
  if Ctypes.is_null unit_ then None
  else
    Fun.protect
      ~finally:(fun () -> F.dispose_unit unit_)
      (fun () -> Some (read unit_))

type place = { file : Path.t option; line : int; offset : Source.Offset.t }
type error = { message : string; place : place }
type warning = { message : string; flag : string; place : place }

let path_of file = taken (F.file_name file) |> Path.of_string

(* C has no way to return several values, so [F.place] writes them to addresses
   that it is given. *)
let place_of location =
  let file = allocate (ptr void) null in
  let line = allocate uint Unsigned.UInt.zero in
  let column = allocate uint Unsigned.UInt.zero in
  let offset = allocate uint Unsigned.UInt.zero in
  F.place location file line column offset;
  {
    file = (if Ctypes.is_null !@file then None else Some (path_of !@file));
    line = Unsigned.UInt.to_int !@line;
    offset = Source.Offset.of_int (Unsigned.UInt.to_int !@offset);
  }

let diagnostics unit_ =
  List.init
    (Unsigned.UInt.to_int (F.diagnostic_count unit_))
    (fun i -> F.diagnostic unit_ (Unsigned.UInt.of_int i))

let errors unit_ : error list =
  diagnostics unit_
  |> List.filter (fun diagnostic -> F.severity diagnostic >= T.severity_error)
  |> List.map (fun diagnostic : error ->
      {
        message = taken (F.diagnostic_text diagnostic);
        place = place_of (F.diagnostic_location diagnostic);
      })

let warnings unit_ =
  diagnostics unit_
  |> List.filter (fun diagnostic -> F.severity diagnostic = T.severity_warning)
  |> List.map (fun diagnostic ->
      {
        message = taken (F.diagnostic_text diagnostic);
        flag =
          taken (F.diagnostic_option diagnostic (from_voidp T.cx_string null));
        place = place_of (F.diagnostic_location diagnostic);
      })

type inclusion = { file : Path.t; depth : int }

(* The file that was parsed is at depth 0. *)
let inclusions unit_ =
  let found = ref [] in
  let visit file _ depth _ =
    found :=
      { file = path_of file; depth = Unsigned.UInt.to_int depth } :: !found
  in
  F.visit_inclusions unit_ visit null;
  List.rev !found

let files unit_ = inclusions unit_ |> List.map (fun { file; _ } -> file)

let included unit_ =
  inclusions unit_
  |> List.filter_map (fun { file; depth } ->
      if depth = 1 then Some file else None)

(* Declarations *)

type kind =
  | Function
  | Variable
  | Typedef
  | Struct
  | Union
  | Enum
  | Enumerator
  | Field
  | Macro
  | Reference
  | Type_reference
  | Wrapper
  | Asm_label
  | Must_be_used
  | String_literal
  | Compound_literal
  | Size
  | Other

module Codes = Map.Make (Int)

let kinds =
  Codes.of_list
    [
      (T.function_decl, Function);
      (T.var_decl, Variable);
      (T.typedef_decl, Typedef);
      (T.struct_decl, Struct);
      (T.union_decl, Union);
      (T.enum_decl, Enum);
      (T.enum_constant_decl, Enumerator);
      (T.field_decl, Field);
      (T.macro_definition, Macro);
      (T.reference, Reference);
      (T.type_reference, Type_reference);
      (T.unexposed_expr, Wrapper);
      (T.paren_expr, Wrapper);
      (T.string_literal, String_literal);
      (T.compound_literal, Compound_literal);
      (T.size_of, Size);
      (T.asm_label, Asm_label);
      (T.must_be_used, Must_be_used);
    ]

let kind cursor =
  Codes.find_opt (getf cursor T.cursor_kind) kinds
  |> Option.value ~default:Other

let children cursor =
  let found = ref [] in
  let visit child _ _ =
    found := child :: !found;
    T.visit_continue
  in
  ignore (F.visit_children cursor visit null);
  List.rev !found

let declarations unit_ = children (F.unit_cursor unit_)
let name cursor = taken (F.spelling cursor)
let place cursor = place_of (F.location cursor)
let type_ = F.cursor_type

let parameters cursor =
  List.init (F.parameter_count cursor) (fun i ->
      F.cursor_type (F.parameter cursor (Unsigned.UInt.of_int i)))

(* A macro can go on after a backslash at the end of a line. The token after it
   then has the two in its text, and this takes them out. *)
let without_line_splices text =
  let after_backslash text =
    match String.index_opt text '\n' with
    | Some i when String.trim (String.take i text) = "" ->
        String.drop (i + 1) text
    | _ -> "\\" ^ text
  in
  match String.split_on_char '\\' text with
  | [] -> text
  | first :: rest -> first ^ String.concat "" (List.map after_backslash rest)

let tokens unit_ cursor =
  let start = allocate (ptr T.token) (from_voidp T.token null) in
  let count = allocate uint Unsigned.UInt.zero in
  F.tokenize unit_ (F.extent cursor) start count;
  let spellings =
    CArray.from_ptr !@start (Unsigned.UInt.to_int !@count)
    |> CArray.to_list
    |> List.map (fun token ->
        taken (F.token_spelling unit_ token) |> without_line_splices)
  in
  F.dispose_tokens unit_ !@start !@count;
  spellings

let printed cursor ~with_ property =
  let policy = F.printing_policy cursor in
  F.set_printing_property policy property with_;
  let text = taken (F.pretty_printed cursor policy) in
  F.dispose_printing_policy policy;
  text

(* A type with no tag is not shown with the path of its file. *)
let source cursor =
  printed cursor ~with_:Unsigned.UInt.zero T.anonymous_tag_locations

let head cursor = printed cursor ~with_:Unsigned.UInt.one T.without_bodies

let parameter_heads cursor =
  List.init (F.parameter_count cursor) (fun i ->
      head (F.parameter cursor (Unsigned.UInt.of_int i)))

(* With no text in the attribute, or if it is for some systems only, the text is
   empty. *)
let unavailable cursor =
  if F.availability cursor <> T.not_available then None
  else
    let flag () = allocate int 0 in
    let text () = allocate_n T.cx_string ~count:1 in
    let deprecated_text = text () and unavailable_text = text () in
    ignore
      (F.platform_availability cursor (flag ()) deprecated_text (flag ())
         unavailable_text null 0);
    ignore (taken !@deprecated_text);
    Some (taken !@unavailable_text)

let definition cursor =
  let found = F.definition cursor in
  if F.is_null found <> 0 then None else Some found

let parent = F.parent
let equal a b = is_set (F.are_equal a b)

module Table = struct
  include Hashtbl.Make (struct
    type t = T.cursor structure

    let equal = equal
    let hash cursor = Unsigned.UInt.to_int (F.hash cursor)
  end)

  let create () = create 16
end

let referenced = F.referenced

let named_by cursor =
  let named = F.referenced cursor in
  if F.is_null named <> 0 then None else Some named

let is_function_like cursor = is_set (F.is_function_like cursor)
let is_anonymous cursor = is_set (F.is_anonymous cursor)
let is_anonymous_member cursor = is_set (F.is_anonymous_member cursor)

let bit_width cursor =
  if is_set (F.is_bit_field cursor) then Some (F.bit_width cursor) else None

type linkage = External | Internal

let is_static cursor = F.storage cursor = T.storage_static
let is_inline cursor = is_set (F.is_inline cursor)

let linkage cursor =
  if is_static cursor then Internal
  else if
    kind cursor = Function
    && is_inline cursor
    && F.storage cursor <> T.storage_extern
  then Internal
  else External

let is_thread_local cursor = F.thread_local cursor <> T.no_thread_local
let field_bit_offset cursor = Signed.LLong.to_int (F.offset cursor)
let underlying = F.underlying
let enum_type = F.enum_type
let signed value = Z.of_int64 (Signed.LLong.to_int64 value)
let unsigned value = Z.of_string (Unsigned.ULLong.to_string value)

(* What clang works out as the value of a cursor. [read] takes it from the
   result by its [kind], which is an integer or a floating number, among
   others. *)
let evaluated cursor read =
  let result = F.evaluate cursor in
  if Ctypes.is_null result then None
  else
    let value = read result ~kind:(F.result_kind result) in
    F.dispose_result result;
    value

let integer_value cursor =
  evaluated cursor @@ fun result ~kind ->
  if kind <> T.evaluated_int then None
  else if is_set (F.result_is_unsigned result) then
    Some (unsigned (F.result_unsigned_value result))
  else Some (signed (F.result_value result))

let floating_value cursor =
  evaluated cursor @@ fun result ~kind ->
  if kind <> T.evaluated_float then None
  else Some (Floating.of_float (F.result_double result))

(* Types *)

type 'unit shape =
  | Void
  | Bool
  | Integer of Integer.t
  | Floating of Floating.t
  | Pointer of 'unit ty
  | Record of 'unit cursor
  | Enumeration of 'unit cursor
  | Function_type
  | Array of { element : 'unit ty; length : int }
  | Unsized_array of 'unit ty
  | Invalid
  | Unknown_shape

let integers =
  Codes.of_list
    ([
       (T.char_u, Plain_char Unsigned);
       (T.char_s, Plain_char Signed);
       (T.schar, Ranked (Char, Signed));
       (T.uchar, Ranked (Char, Unsigned));
       (T.short_, Ranked (Short, Signed));
       (T.ushort_, Ranked (Short, Unsigned));
       (T.int_, Ranked (Int, Signed));
       (T.uint_, Ranked (Int, Unsigned));
       (T.long_, Ranked (Long, Signed));
       (T.ulong_, Ranked (Long, Unsigned));
       (T.longlong, Ranked (Long_long, Signed));
       (T.ulonglong, Ranked (Long_long, Unsigned));
     ]
      : (int * Integer.t) list)

(* Goes through typedefs and the like one by one. Clang can also give the type
   at the end of them, the canonical one, but that has lost the `_Nonnull` of a
   pointer inside it. *)
let rec shape ty =
  let kind = getf ty T.ty_kind in
  let is other = kind = other in
  match Codes.find_opt kind integers with
  | Some integer -> Integer integer
  | None ->
      if is T.typedef_ then shape (F.underlying (F.declaration ty))
      else if is T.elaborated then shape (F.named ty)
      else if is T.attributed then shape (F.modified ty)
      else if is T.void_ then Void
      else if is T.bool_ then Bool
      else if is T.float_ then Floating Float
      else if is T.double_ then Floating Double
        (* The headers are read for the host. *)
      else if is T.long_double then
        Floating (Long_double Target.host.long_double)
      else if is T.pointer then Pointer (F.pointee ty)
      else if is T.record then Record (F.declaration ty)
      else if is T.enum then Enumeration (F.declaration ty)
      else if is T.function_proto || is T.function_no_proto then Function_type
      else if is T.constant_array then
        Array
          { element = F.element ty; length = Signed.LLong.to_int (F.length ty) }
      else if is T.incomplete_array || is T.variable_array then
        Unsized_array (F.element ty)
      else if is T.invalid then Invalid
      else
        (* Other ways of writing a type, such as `typeof`. *)
        let canonical = F.canonical ty in
        if getf canonical T.ty_kind = kind then Unknown_shape
        else shape canonical

let text ty = taken (F.type_text ty)
let text_of_what_it_is ty = text (F.canonical ty)
let is_const ty = is_set (F.is_const (F.canonical ty))
let is_volatile ty = is_set (F.is_volatile (F.canonical ty))
let is_restrict ty = is_set (F.is_restrict (F.canonical ty))
let is_non_null ty = F.nullability ty = T.non_null
let size ty = Signed.LLong.to_int (F.size ty)
let member_bit_offset ty name = Signed.LLong.to_int (F.member_offset ty name)
let alignment ty = Signed.LLong.to_int (F.alignment (F.canonical ty))
let alignment_with_typedefs ty = Signed.LLong.to_int (F.alignment ty)

type 'unit signature = {
  result : 'unit ty;
  params : 'unit ty list;
  is_variadic : bool;
}

let signature ty =
  {
    result = F.result ty;
    params =
      List.init (F.argument_count ty) (fun i ->
          F.argument ty (Unsigned.UInt.of_int i));
    is_variadic = is_set (F.is_variadic ty);
  }

type function_attribute = Never_returns | Called_differently

(* Whether a parameter starts at [position], as the attribute in
   `void (int, __attribute__((noescape)) int * )`. *)
let starts_parameter text position =
  let before = String.sub text 0 position in
  String.ends_with ~suffix:"(" before || String.ends_with ~suffix:", " before

(* How many times [word] is in [text], but for the attribute of a parameter, which
   is not in the type of the parameter. *)
let occurrences word text =
  let rec count from found =
    match String.find ~from word text with
    | Some at ->
        count (at + 1) (if starts_parameter text at then found else found + 1)
    | None -> found
  in
  count 0 0

(* libclang has such an attribute only in the text of the type, in the middle of it
   if the function returns a pointer to another one:

     void ( *(int) __attribute__((noreturn)))(int)

   The text also has those of each type in it, and a parameter or a result has the
   same text there as alone. So [ty] has one of its own if there are more than in
   all the parts together. *)
let function_attribute ty =
  let of_its_own word =
    let count ty = occurrences word (text_of_what_it_is ty) in
    let { result; params; is_variadic = _ } = signature (F.canonical ty) in
    count ty
    - List.fold ~init:0 (fun sum ty -> sum + count ty) (result :: params)
  in
  let never_returns = of_its_own "__attribute__((noreturn))" in
  (* The second word is that of `__arm_streaming` and the like. *)
  if of_its_own "__attribute__((" + of_its_own " __arm_" > never_returns then
    Some Called_differently
  else if never_returns > 0 then Some Never_returns
  else None

let enumerator_value ~enum cursor =
  match shape (enum_type enum) with
  | Integer integer when Integer.sign integer = Unsigned ->
      unsigned (F.enum_unsigned_value cursor)
  | _ -> signed (F.enum_value cursor)
