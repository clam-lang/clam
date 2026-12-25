; Names declared in a function, so that a use is highlighted as its declaration is.

[
  (fn_decl)
  (block)
  (if_stmt)
  (switch_stmt)
  (case_clause)
  (for_stmt)
] @local.scope

(param name: (identifier) @local.definition)
(variable name: (identifier) @local.definition)
(case_pattern binding: (identifier) @local.definition)

(e_path (path . (identifier) @local.reference .))
(type_or_expr (path . (identifier) @local.reference .))
