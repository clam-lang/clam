; inherits: clam

(import_decl "import" @keyword.import)
(import_decl name: (path (identifier) @variable .))
(import_decl name: (path (identifier) @function .) (param_list))

(fn_decl name: (path (identifier) @function .))
(type_def (path (identifier) @type.definition .))
["read volatile" "write volatile"] @keyword.modifier
"->" @punctuation.delimiter
