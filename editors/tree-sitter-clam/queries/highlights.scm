; Later patterns win in Neovim and in tree-sitter's own highlighter, so the
; general ones come first.

(identifier) @variable

; --- Naming convention, not syntax ---------------------------------------
; A bare name in an expression says nothing about what it names. These two
; patterns guess from its spelling. Delete them to highlight by position only.
((e_path (path (identifier) @constant .))
  (#match? @constant "^[A-Z][A-Z0-9_]+$"))
((e_path (path (identifier) @type .))
  (#match? @type "^[A-Z][A-Za-z0-9]*[a-z][A-Za-z0-9]*$"))
((type_or_expr (path (identifier) @type .))
  (#match? @type "^[A-Z][A-Za-z0-9]*[a-z][A-Za-z0-9]*$"))
; -------------------------------------------------------------------------

; Types

(ty_basic) @type.builtin
(auto_arg) @type.builtin
(ty_name (path (identifier) @type .))
(ty_tag (path (identifier) @type .))
(type_def name: (identifier) @type.definition)
(type_param (identifier) @type.definition)
(type_binding name: (identifier) @type)
(qualifier) @keyword.modifier

; Declarations

(fn_decl name: (identifier) @function)
(param name: (identifier) @variable.parameter)
(member_declarator name: (identifier) @property)
(enumerator name: (identifier) @constant)
(attr prefix: (identifier) @attribute)
(attr name: (identifier) @attribute)

; Expressions

(e_member member: (identifier) @property)
(designator member: (identifier) @property)
(case_pattern case: (identifier) @property)
(e_call function: (e_path (path (identifier) @function.call .)))
(e_call function: (e_member member: (identifier) @function.method.call))

(macro_name) @function.macro
((macro_name) @keyword.import
  (#eq? @keyword.import "#include"))

(number) @number
(char) @character
(string) @string
(escape_sequence) @string.escape
[(true) (false)] @boolean
(nullptr) @constant.builtin
(comment) @comment

; Statements

(labeled_stmt label: (identifier) @label)
(break_stmt label: (identifier) @label)
(continue_stmt label: (identifier) @label)

; Modules

(path (identifier) @module . "::")
(module_decl name: (identifier) @module)
(functor_param name: (identifier) @module)
(me_path (path (identifier) @module .))
(me_apply (path (identifier) @module .))
(module_args (path (identifier) @module .))
(using_decl module: (path (identifier) @module .))
(module_type_decl name: (identifier) @type.definition)
(mt_path (path (identifier) @type .))
(mt_with (path (identifier) @type .))

; Keywords

[
  "type" "module" "using" "struct" "union" "enum" "typeof" "typeof_unqual"
  "static_assert" "_Static_assert" "defer" "_Defer" "auto"
] @keyword

[
  "static" "extern" "constexpr" "thread_local" "_Thread_local" "register"
  "inline" "_Noreturn" "alignas" "_Alignas"
] @keyword.modifier

["if" "else" "switch" "case" "default"] @keyword.conditional
["while" "do" "for" "loop" "break" "continue"] @keyword.repeat
"return" @keyword.return
["sizeof" "alignof" "_Alignof"] @keyword.operator

; Operators and punctuation

[
  "=" "+=" "-=" "*=" "/=" "%=" "<<=" ">>=" "&=" "^=" "|="
  "+" "-" "*" "/" "%" "<<" ">>" "&" "|" "^" "~" "!"
  "==" "!=" "<" ">" "<=" ">=" "&&" "||" "++" "--" "?" "??" ".."
] @operator

["(" ")" "[" "]" "{" "}"] @punctuation.bracket
(type_args ["<" ">"] @punctuation.bracket)
(type_params ["<" ">"] @punctuation.bracket)
(type_bindings ["<" ">"] @punctuation.bracket)

[";" "," ":" "::" "."] @punctuation.delimiter
(variadic) @punctuation.special
(pointer_suffix) @operator
(optional_suffix) @operator
