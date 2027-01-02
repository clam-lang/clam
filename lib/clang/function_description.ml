(* The functions of libclang's header that {!Clang} calls, for [ctypes]. The top
   of [type_description.ml] says how this is used.

   Each function has the types that it takes, and after [returning] what it
   gives. The C

     CXType clang_getCursorType(CXCursor C);

   is

     foreign "clang_getCursorType" (Types.cursor @-> returning Types.ty)

   Units, files, diagnostics and the results of an evaluation are pointers whose
   target is not known, so each is a [ptr void]. *)

open Ctypes
module Types = Types_generated

let visitor =
  typedef
    (Foreign.funptr
       (Types.cursor @-> Types.cursor @-> ptr void @-> returning int))
    "CXCursorVisitor"

let inclusion_visitor =
  typedef
    (Foreign.funptr
       (ptr void @-> ptr Types.location @-> uint @-> ptr void @-> returning void))
    "CXInclusionVisitor"

let arguments = typedef (ptr (ptr char)) "char const* const*"

module Functions (F : Ctypes.FOREIGN) = struct
  open F

  let create_index =
    foreign "clang_createIndex" (int @-> int @-> returning (ptr void))

  let parse =
    foreign "clang_parseTranslationUnit"
      (ptr void @-> string @-> arguments @-> int @-> ptr Types.unsaved @-> uint
     @-> uint
      @-> returning (ptr void))

  (* From the C library, which `clang-c/Index.h` does not include. *)
  let copy_bytes =
    foreign "memcpy"
      (ptr char @-> ocaml_string @-> size_t @-> returning (ptr void))

  let dispose_unit =
    foreign "clang_disposeTranslationUnit" (ptr void @-> returning void)

  let visit_inclusions =
    foreign "clang_getInclusions"
      (ptr void @-> inclusion_visitor @-> ptr void @-> returning void)

  let unit_cursor =
    foreign "clang_getTranslationUnitCursor"
      (ptr void @-> returning Types.cursor)

  let c_string =
    foreign "clang_getCString" (Types.cx_string @-> returning string)

  let dispose_string =
    foreign "clang_disposeString" (Types.cx_string @-> returning void)

  (* Diagnostics *)

  let diagnostic_count =
    foreign "clang_getNumDiagnostics" (ptr void @-> returning uint)

  let diagnostic =
    foreign "clang_getDiagnostic" (ptr void @-> uint @-> returning (ptr void))

  let severity =
    foreign "clang_getDiagnosticSeverity" (ptr void @-> returning int)

  let diagnostic_text =
    foreign "clang_getDiagnosticSpelling"
      (ptr void @-> returning Types.cx_string)

  let diagnostic_option =
    foreign "clang_getDiagnosticOption"
      (ptr void @-> ptr Types.cx_string @-> returning Types.cx_string)

  let diagnostic_location =
    foreign "clang_getDiagnosticLocation" (ptr void @-> returning Types.location)

  let place =
    foreign "clang_getExpansionLocation"
      (Types.location
      @-> ptr (ptr void)
      @-> ptr uint @-> ptr uint @-> ptr uint @-> returning void)

  let file_name =
    foreign "clang_getFileName" (ptr void @-> returning Types.cx_string)

  (* Cursors *)

  let visit_children =
    foreign "clang_visitChildren"
      (Types.cursor @-> visitor @-> ptr void @-> returning uint)

  let of_cursor name result = foreign name (Types.cursor @-> returning result)
  let spelling = of_cursor "clang_getCursorSpelling" Types.cx_string
  let location = of_cursor "clang_getCursorLocation" Types.location
  let cursor_type = of_cursor "clang_getCursorType" Types.ty
  let referenced = of_cursor "clang_getCursorReferenced" Types.cursor
  let definition = of_cursor "clang_getCursorDefinition" Types.cursor
  let parent = of_cursor "clang_getCursorLexicalParent" Types.cursor

  let are_equal =
    foreign "clang_equalCursors"
      (Types.cursor @-> Types.cursor @-> returning uint)

  let hash = of_cursor "clang_hashCursor" uint
  let availability = of_cursor "clang_getCursorAvailability" int

  let platform_availability =
    foreign "clang_getCursorPlatformAvailability"
      (Types.cursor @-> ptr int @-> ptr Types.cx_string @-> ptr int
     @-> ptr Types.cx_string @-> ptr void @-> int @-> returning int)

  let printing_policy = of_cursor "clang_getCursorPrintingPolicy" (ptr void)

  let dispose_printing_policy =
    foreign "clang_PrintingPolicy_dispose" (ptr void @-> returning void)

  let set_printing_property =
    foreign "clang_PrintingPolicy_setProperty"
      (ptr void @-> int @-> uint @-> returning void)

  let pretty_printed =
    foreign "clang_getCursorPrettyPrinted"
      (Types.cursor @-> ptr void @-> returning Types.cx_string)

  let is_null = of_cursor "clang_Cursor_isNull" int
  let is_function_like = of_cursor "clang_Cursor_isMacroFunctionLike" uint
  let is_anonymous = of_cursor "clang_Cursor_isAnonymous" uint
  let is_anonymous_member = of_cursor "clang_Cursor_isAnonymousRecordDecl" uint
  let is_bit_field = of_cursor "clang_Cursor_isBitField" uint
  let bit_width = of_cursor "clang_getFieldDeclBitWidth" int
  let is_inline = of_cursor "clang_Cursor_isFunctionInlined" uint
  let storage = of_cursor "clang_Cursor_getStorageClass" int
  let thread_local = of_cursor "clang_getCursorTLSKind" int
  let offset = of_cursor "clang_Cursor_getOffsetOfField" llong
  let underlying = of_cursor "clang_getTypedefDeclUnderlyingType" Types.ty
  let enum_type = of_cursor "clang_getEnumDeclIntegerType" Types.ty
  let parameter_count = of_cursor "clang_Cursor_getNumArguments" int

  let parameter =
    foreign "clang_Cursor_getArgument"
      (Types.cursor @-> uint @-> returning Types.cursor)

  let enum_value = of_cursor "clang_getEnumConstantDeclValue" llong

  let enum_unsigned_value =
    of_cursor "clang_getEnumConstantDeclUnsignedValue" ullong

  let evaluate = of_cursor "clang_Cursor_Evaluate" (ptr void)

  (* Tokens *)

  let extent = of_cursor "clang_getCursorExtent" Types.range

  let tokenize =
    foreign "clang_tokenize"
      (ptr void @-> Types.range
      @-> ptr (ptr Types.token)
      @-> ptr uint @-> returning void)

  let token_spelling =
    foreign "clang_getTokenSpelling"
      (ptr void @-> Types.token @-> returning Types.cx_string)

  let dispose_tokens =
    foreign "clang_disposeTokens"
      (ptr void @-> ptr Types.token @-> uint @-> returning void)

  (* What a cursor evaluates to *)

  let result_kind =
    foreign "clang_EvalResult_getKind" (ptr void @-> returning int)

  let result_is_unsigned =
    foreign "clang_EvalResult_isUnsignedInt" (ptr void @-> returning uint)

  let result_value =
    foreign "clang_EvalResult_getAsLongLong" (ptr void @-> returning llong)

  let result_unsigned_value =
    foreign "clang_EvalResult_getAsUnsigned" (ptr void @-> returning ullong)

  let result_double =
    foreign "clang_EvalResult_getAsDouble" (ptr void @-> returning double)

  let dispose_result =
    foreign "clang_EvalResult_dispose" (ptr void @-> returning void)

  (* Types *)

  let of_type name result = foreign name (Types.ty @-> returning result)

  let member_offset =
    foreign "clang_Type_getOffsetOf" (Types.ty @-> string @-> returning llong)

  let type_text = of_type "clang_getTypeSpelling" Types.cx_string
  let canonical = of_type "clang_getCanonicalType" Types.ty
  let declaration = of_type "clang_getTypeDeclaration" Types.cursor
  let named = of_type "clang_Type_getNamedType" Types.ty
  let modified = of_type "clang_Type_getModifiedType" Types.ty
  let nullability = of_type "clang_Type_getNullability" int
  let pointee = of_type "clang_getPointeeType" Types.ty
  let result = of_type "clang_getResultType" Types.ty
  let argument_count = of_type "clang_getNumArgTypes" int
  let is_variadic = of_type "clang_isFunctionTypeVariadic" uint
  let element = of_type "clang_getArrayElementType" Types.ty
  let length = of_type "clang_getArraySize" llong
  let size = of_type "clang_Type_getSizeOf" llong
  let alignment = of_type "clang_Type_getAlignOf" llong
  let is_const = of_type "clang_isConstQualifiedType" uint
  let is_volatile = of_type "clang_isVolatileQualifiedType" uint
  let is_restrict = of_type "clang_isRestrictQualifiedType" uint

  let argument =
    foreign "clang_getArgType" (Types.ty @-> uint @-> returning Types.ty)
end
