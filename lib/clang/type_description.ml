(* The structs and constants of libclang's header, for [ctypes].

   There is no C of ours that calls libclang. We describe the parts that we need
   in OCaml, and [ctypes] writes the C at build time:

     type_description.ml       the structs and constants
     function_description.ml   the functions
            |
            |  dune runs [ctypes] with <clang-c/Index.h>
            v
     module C, with [C.Types] and [C.Functions]
            |
            v
     clang.ml                  the only user of [C]

   The C compiler sees both our description and the header, so a wrong type of a
   function does not compile. Only the functions that libclang calls back are
   not checked. *)

module Types (F : Ctypes.TYPE) = struct
  open F

  (* Every field is needed, not only those that are read: libffi works out from
     them how a struct is passed to a callback. *)

  type cursor

  let cursor : cursor Ctypes.structure typ =
    typedef (structure "CXCursor") "CXCursor"

  let cursor_kind = field cursor "kind" int
  let _ = field cursor "xdata" int
  let _ = field cursor "data[0]" (ptr void)
  let _ = field cursor "data[1]" (ptr void)
  let _ = field cursor "data[2]" (ptr void)
  let () = seal cursor

  type ty

  let ty : ty Ctypes.structure typ = typedef (structure "CXType") "CXType"
  let ty_kind = field ty "kind" int
  let _ = field ty "data[0]" (ptr void)
  let _ = field ty "data[1]" (ptr void)
  let () = seal ty

  type cx_string

  let cx_string : cx_string Ctypes.structure typ =
    typedef (structure "CXString") "CXString"

  let _ = field cx_string "data" (ptr void)
  let _ = field cx_string "private_flags" uint
  let () = seal cx_string

  type location

  let location : location Ctypes.structure typ =
    typedef (structure "CXSourceLocation") "CXSourceLocation"

  let _ = field location "ptr_data[0]" (ptr void)
  let _ = field location "ptr_data[1]" (ptr void)
  let _ = field location "int_data" uint
  let () = seal location

  type range

  let range : range Ctypes.structure typ =
    typedef (structure "CXSourceRange") "CXSourceRange"

  let _ = field range "ptr_data[0]" (ptr void)
  let _ = field range "ptr_data[1]" (ptr void)
  let _ = field range "begin_int_data" uint
  let _ = field range "end_int_data" uint
  let () = seal range

  type token

  let token : token Ctypes.structure typ =
    typedef (structure "CXToken") "CXToken"

  let _ = field token "int_data[0]" uint
  let _ = field token "int_data[1]" uint
  let _ = field token "int_data[2]" uint
  let _ = field token "int_data[3]" uint
  let _ = field token "ptr_data" (ptr void)
  let () = seal token

  type unsaved

  let unsaved : unsaved Ctypes.structure typ =
    typedef (structure "CXUnsavedFile") "struct CXUnsavedFile"

  let unsaved_name = field unsaved "Filename" (ptr char)
  let unsaved_contents = field unsaved "Contents" (ptr char)
  let unsaved_length = field unsaved "Length" ulong
  let () = seal unsaved
  let int_constant name = constant name int
  let visit_continue = int_constant "CXChildVisit_Continue"

  let detailed_record =
    int_constant "CXTranslationUnit_DetailedPreprocessingRecord"

  let attributed_types = int_constant "CXTranslationUnit_IncludeAttributedTypes"
  let severity_warning = int_constant "CXDiagnostic_Warning"
  let severity_error = int_constant "CXDiagnostic_Error"

  let anonymous_tag_locations =
    int_constant "CXPrintingPolicy_AnonymousTagLocations"

  let without_bodies = int_constant "CXPrintingPolicy_TerseOutput"
  let not_available = int_constant "CXAvailability_NotAvailable"
  let storage_static = int_constant "CX_SC_Static"
  let storage_extern = int_constant "CX_SC_Extern"
  let non_null = int_constant "CXTypeNullability_NonNull"
  let evaluated_int = int_constant "CXEval_Int"
  let evaluated_float = int_constant "CXEval_Float"
  let no_thread_local = int_constant "CXTLS_None"

  (* Kinds of cursors *)

  let struct_decl = int_constant "CXCursor_StructDecl"
  let union_decl = int_constant "CXCursor_UnionDecl"
  let enum_decl = int_constant "CXCursor_EnumDecl"
  let enum_constant_decl = int_constant "CXCursor_EnumConstantDecl"
  let field_decl = int_constant "CXCursor_FieldDecl"
  let function_decl = int_constant "CXCursor_FunctionDecl"
  let var_decl = int_constant "CXCursor_VarDecl"
  let typedef_decl = int_constant "CXCursor_TypedefDecl"
  let macro_definition = int_constant "CXCursor_MacroDefinition"
  let reference = int_constant "CXCursor_DeclRefExpr"
  let type_reference = int_constant "CXCursor_TypeRef"
  let asm_label = int_constant "CXCursor_AsmLabelAttr"
  let must_be_used = int_constant "CXCursor_WarnUnusedResultAttr"
  let unexposed_expr = int_constant "CXCursor_UnexposedExpr"
  let paren_expr = int_constant "CXCursor_ParenExpr"
  let string_literal = int_constant "CXCursor_StringLiteral"
  let size_of = int_constant "CXCursor_UnaryExpr"
  let compound_literal = int_constant "CXCursor_CompoundLiteralExpr"

  (* Kinds of types *)

  let invalid = int_constant "CXType_Invalid"
  let void_ = int_constant "CXType_Void"
  let bool_ = int_constant "CXType_Bool"
  let char_u = int_constant "CXType_Char_U"
  let char_s = int_constant "CXType_Char_S"
  let schar = int_constant "CXType_SChar"
  let uchar = int_constant "CXType_UChar"
  let short_ = int_constant "CXType_Short"
  let ushort_ = int_constant "CXType_UShort"
  let int_ = int_constant "CXType_Int"
  let uint_ = int_constant "CXType_UInt"
  let long_ = int_constant "CXType_Long"
  let ulong_ = int_constant "CXType_ULong"
  let longlong = int_constant "CXType_LongLong"
  let ulonglong = int_constant "CXType_ULongLong"
  let float_ = int_constant "CXType_Float"
  let double_ = int_constant "CXType_Double"
  let long_double = int_constant "CXType_LongDouble"
  let pointer = int_constant "CXType_Pointer"
  let record = int_constant "CXType_Record"
  let enum = int_constant "CXType_Enum"
  let typedef_ = int_constant "CXType_Typedef"
  let elaborated = int_constant "CXType_Elaborated"
  let attributed = int_constant "CXType_Attributed"
  let function_proto = int_constant "CXType_FunctionProto"
  let function_no_proto = int_constant "CXType_FunctionNoProto"
  let constant_array = int_constant "CXType_ConstantArray"
  let incomplete_array = int_constant "CXType_IncompleteArray"
  let variable_array = int_constant "CXType_VariableArray"
end
