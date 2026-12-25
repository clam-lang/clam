; Indents for nvim-treesitter. Captures that start on one row indent only once.

[
  (block)
  (member_list)
  (enumerator_list)
  (module_body)
  (mt_body)
  (using_names)
  (e_braced)
  (switch_stmt)
  (me_switch)
] @indent.begin

; The line after a label is indented before the clause has a body.
((case_clause) @indent.begin
  (#set! indent.immediate))

; A continuation line of a statement or a declaration.
[
  (type_def)
  (var_decl)
  (member)
  (expr_stmt)
  (assign_stmt)
  (return_stmt)
  (static_assert)
] @indent.begin

[
  "}"
  ")"
] @indent.branch

[
  (block "}" @indent.end)
  (module_body "}" @indent.end)
  (mt_body "}" @indent.end)
  (switch_stmt "}" @indent.end)
]

; The line after a finished statement belongs to what encloses it. Not in a
; `case_clause`, which ends at its last statement and so does not enclose that line.
(file (_ ";" @indent.end))
(module_body (_ ";" @indent.end))
(mt_body (_ ";" @indent.end))
(block (_ ";" @indent.end))
(block (if_stmt (_ ";" @indent.end)))
(block (while_stmt (_ ";" @indent.end)))
(block (for_stmt (_ ";" @indent.end)))
(block (for_stmt (if_stmt (_ ";" @indent.end))))
(block (while_stmt (if_stmt (_ ";" @indent.end))))
(block (if_stmt (if_stmt (_ ";" @indent.end))))

; The labels after the first are inside the clause but line up with the first.
(case_clause
  (case_label)
  .
  (case_label) @indent.branch)

([
  (param_list)
  (fn_suffix)
  (arg_list)
  (macro_args)
  (functor_params)
  (module_args)
  (e_paren)
] @indent.align
  (#set! indent.open_delimiter "(")
  (#set! indent.close_delimiter ")"))

([
  (cond_header)
  (for_header)
] @indent.align
  (#lua-match? @indent.align "\n")
  (#set! indent.open_delimiter "(")
  (#set! indent.close_delimiter ")"))

; A header with no body yet.
([
  (cond_header)
  (for_header)
] @indent.begin
  (#not-lua-match? @indent.begin "\n")
  (#set! indent.immediate))

(ERROR
  [
    "{"
    "else"
  ] @indent.begin)

; Bodies without braces.
((while_stmt
  body: (_) @_body) @indent.begin
  (#not-kind-eq? @_body "block"))

((for_stmt
  body: (_) @_body) @indent.begin
  (#not-kind-eq? @_body "block"))

((do_stmt
  body: (_) @_body
  "while" @indent.branch) @indent.begin
  (#not-kind-eq? @_body "block"))

((if_stmt
  then: (_) @_then) @indent.begin
  (#not-kind-eq? @_then "block"))

((if_stmt
  then: (_) @_then
  "else" @indent.branch)
  (#not-kind-eq? @_then "block"))

; That `if` also indents what follows its `else`, which has an indent of its own.
((if_stmt
  then: (_) @_then
  else: [
    (block) @indent.dedent
    (if_stmt) @indent.dedent
  ])
  (#not-kind-eq? @_then "block"))

((if_stmt
  then: (_) @_then
  else: (if_stmt
    then: (block) @indent.dedent))
  (#not-kind-eq? @_then "block"))

((if_stmt
  then: (block)
  else: (_) @indent.begin)
  (#not-kind-eq? @indent.begin "block" "if_stmt")
  (#set! indent.immediate)
  (#set! indent.start_at_same_line))

(comment) @indent.auto
