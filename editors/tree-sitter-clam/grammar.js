/**
 * Tree-sitter grammar for Clam. Rules follow the order of SPEC.md's sections,
 * and nodes are named after the reference parser's kinds (lib/cst/green.ml).
 */

/// <reference types="tree-sitter-cli/dsl" />
// @ts-check

const PREC = {
  cond: 2,
  default: 3,
  logical_or: 4,
  logical_and: 5,
  bit_or: 6,
  bit_xor: 7,
  bit_and: 8,
  equality: 9,
  relational: 10,
  shift: 11,
  additive: 12,
  multiplicative: 13,
  prefix: 14,
  postfix: 15,
};

// Dynamic precedence picks between readings that both parse (SPEC.md section 3
// and docs/internals/parser.md, "Type or expression").
const DYN = { declaration: 100, type_or_expr: 2, function_type: -1, cast: -5 };

const commaSep1 = (rule) => seq(rule, repeat(seq(',', rule)));
const commaSep = (rule) => optional(commaSep1(rule));
const trailingComma = (rule) => seq(commaSep1(rule), optional(','));

const qualifiersAnd = ($) => seq(repeat1($.qualifier), repeat(seq($._specifier, repeat($.qualifier))));

const varDeclHead = ($) =>
  seq(
    optional($._attrs),
    repeat($._specifier),
    choice(
      $.type,
      seq('auto', repeat($._specifier), optional(choice($.type, qualifiersAnd($)))),
      seq(qualifiersAnd($), 'auto', repeat(choice($._specifier, $.qualifier))),
    ),
  );

// Keywords are reserved everywhere; a raw identifier is how one is used as a name.
const KEYWORDS = [
  'alignas', 'alignof', 'auto', 'bool', 'break', 'case', 'char', 'const', 'constexpr',
  'continue', 'default', 'defer', 'do', 'double', 'else', 'enum', 'extern',
  'false', 'float', 'for', 'if', 'inline', 'int', 'long', 'loop', 'module', 'nullptr', 'register',
  'restrict', 'return', 'short', 'signed', 'sizeof', 'static', 'static_assert', 'struct',
  'switch', 'thread_local', 'true', 'type', 'typeof', 'typeof_unqual', 'union', 'unsigned',
  'using', 'void', 'volatile', 'while', '_Alignas', '_Alignof', '_Bool', '_Complex', '_Decimal128',
  '_Decimal32', '_Decimal64', '_Defer', '_Imaginary', '_Noreturn', '_Static_assert', '_Thread_local',
];

const ASSIGNMENT_OPERATORS = ['=', '*=', '/=', '%=', '+=', '-=', '<<=', '>>=', '&=', '^=', '|='];
const assignment = ($) =>
  seq(
    field('left', $._expression),
    field('operator', choice(...ASSIGNMENT_OPERATORS)),
    field('right', $._expression),
  );

const DEC = /[0-9]('?[0-9])*/;
const HEX = /[0-9a-fA-F]('?[0-9a-fA-F])*/;
const EXP = /[eE][+-]?[0-9]+/;
const BIN_EXP = /[pP][+-]?[0-9]+/;
const INT_SUFFIX = /[uUlLwWbBzZ]*/;
const SUFFIX = /[uUlLwWbBzZfFdD]*/;

module.exports = grammar({
  name: 'clam',

  word: ($) => $.identifier,

  extras: ($) => [/\s/, /\\\r?\n/, $.comment],

  reserved: { global: (_) => KEYWORDS },

  supertypes: ($) => [$._expression, $._statement, $._declaration],

  conflicts: ($) => [
    // `int(int)[3]` or `int(int)[[unsequenced]]`.
    [$.fn_suffix],
    // A name starts a type or an expression: a block item, a condition, a for clause.
    [$.ty_name, $.e_path],
    // An operand of sizeof, typeof, alignas or a macro can also be the form that is both.
    [$.ty_name, $.e_path, $.type_or_expr],
    [$.ty_name, $.type_or_expr],
    // `[[` after a case body starts the attributes of its next statement or of the next label.
    [$.case_clause],
  ],

  rules: {
    file: ($) => repeat($._declaration),

    // 1. Lexical elements

    identifier: (_) => /[A-Za-z_][A-Za-z0-9_]*|`[A-Za-z_][A-Za-z0-9_]*`/,

    macro_name: (_) => /#[A-Za-z_][A-Za-z0-9_]*/,

    comment: (_) =>
      token(
        choice(
          seq('//', /(\\+(.|\r?\n)|[^\\\n])*/),
          seq('/*', /[^*]*\*+([^/*][^*]*\*+)*/, '/'),
        ),
      ),

    // A final `.` is a token of its own so that `1..2` is `1`, `..`, `2`.
    number: ($) =>
      seq($._number, optional(choice(token.immediate('.'), token.immediate(/\.[fFlL]/)))),

    _number: (_) =>
      token(
        choice(
          seq(/0[xX]/, HEX, optional(seq(optional(seq('.', optional(HEX))), BIN_EXP)), INT_SUFFIX),
          seq(/0[xX]\./, HEX, BIN_EXP, INT_SUFFIX),
          seq(/0[bB][01]('?[01])*/, INT_SUFFIX),
          seq(DEC, optional(choice(seq('.', DEC, optional(EXP)), seq('.', EXP), EXP)), SUFFIX),
          seq('.', DEC, optional(EXP), SUFFIX),
        ),
      ),

    char: ($) =>
      seq(
        choice("'", "u8'", "u'", "U'", "L'"),
        repeat1(choice($.escape_sequence, alias(token.immediate(/[^\n'\\]/), $.character))),
        "'",
      ),

    string: ($) =>
      seq(
        choice('"', 'c"', 'u8"', 'u"', 'U"', 'L"'),
        repeat(
          choice(
            alias(token.immediate(prec(1, /[^\\"\n]+/)), $.string_content),
            $.escape_sequence,
          ),
        ),
        '"',
      ),

    escape_sequence: (_) =>
      token.immediate(
        seq('\\', choice(/[^xuU0-7]/, /[0-7]{1,3}/, /x[0-9a-fA-F]+/, /u[0-9a-fA-F]{4}/, /U[0-9a-fA-F]{8}/)),
      ),

    true: (_) => 'true',
    false: (_) => 'false',
    nullptr: (_) => 'nullptr',

    // 2. Types

    type: ($) =>
      seq(
        repeat($.qualifier),
        field('specifier', $._type_specifier),
        repeat(choice($.qualifier, $.pointer_suffix, $.optional_suffix, $.array_suffix, $.fn_suffix)),
      ),

    qualifier: (_) => choice('const', 'volatile', 'restrict'),

    _type_specifier: ($) =>
      choice($.ty_basic, $.ty_name, $.ty_struct, $.ty_enum, $.ty_enum_union, $.ty_tag, $.ty_typeof),

    ty_basic: (_) =>
      repeat1(
        choice(
          'void', 'bool', '_Bool', 'char', 'short', 'int', 'long', 'signed', 'unsigned',
          'float', 'double', '_Complex', '_Imaginary', '_Decimal32', '_Decimal64', '_Decimal128',
        ),
      ),

    ty_name: ($) => seq($.path, optional($.type_args)),

    path: ($) => $._path,
    _path: ($) => choice($.identifier, seq($._path, '::', $.identifier)),

    type_args: ($) => seq('<', commaSep1(choice($.type, $.auto_arg)), '>'),
    auto_arg: (_) => 'auto',

    ty_struct: ($) => seq(choice('struct', 'union'), $.member_list),
    ty_enum: ($) => seq('enum', optional($._enum_type), $.enumerator_list),
    ty_enum_union: ($) => seq('enum', 'union', optional($._enum_type), $.member_list),
    _enum_type: ($) => seq(':', field('underlying', $.type)),
    ty_tag: ($) => seq(choice('struct', 'union', 'enum'), $.path),
    ty_typeof: ($) => seq(choice('typeof', 'typeof_unqual'), '(', $._operand, ')'),

    member_list: ($) => seq('{', repeat(choice($.member, $.static_assert)), '}'),
    member: ($) =>
      seq(optional($._attrs), repeat($.alignas), $.type, commaSep($.member_declarator), ';'),
    member_declarator: ($) =>
      choice(
        seq(field('name', $.identifier), optional(seq(':', field('width', $._expression)))),
        seq(':', field('width', $._expression)),
      ),

    enumerator_list: ($) => seq('{', trailingComma($.enumerator), '}'),
    enumerator: ($) =>
      seq(field('name', $.identifier), optional($._attrs), optional(seq('=', field('value', $._expression)))),

    pointer_suffix: (_) => '*',
    optional_suffix: (_) => '?',
    array_suffix: ($) => seq('[', optional(choice(field('length', $._expression), '*')), ']'),
    // `sizeof(a * (b))` and `sizeof(a < b > (c))` are expressions, and not function types.
    fn_suffix: ($) => prec.dynamic(DYN.function_type, seq($._params, optional($._attrs))),

    _params: ($) =>
      seq('(', optional(choice($.variadic, seq(commaSep1($.param), optional(seq(',', $.variadic))))), ')'),
    param: ($) => seq(optional($._attrs), $.type, optional(field('name', $.identifier))),
    variadic: (_) => '...',

    // A path, then indexes and argument lists: a type or an expression, and
    // name resolution decides which.
    type_or_expr: ($) =>
      prec.dynamic(DYN.type_or_expr, seq($.path, repeat(choice($.neutral_index, $.neutral_args)))),
    neutral_index: ($) => seq('[', $._expression, ']'),
    neutral_args: ($) => seq('(', commaSep($.type_or_expr), ')'),

    _type_operand: ($) => choice($.type, $.type_or_expr),
    _operand: ($) => choice($.type, $.type_or_expr, $._expression),

    // 3. Declarations

    _declaration: ($) =>
      choice(
        $.type_def,
        $.var_decl,
        $.fn_decl,
        $.module_decl,
        $.module_type_decl,
        $.using_decl,
        $.static_assert,
        $.attr_decl,
        $.macro_decl,
      ),

    type_def: ($) =>
      seq(
        optional($._attrs),
        'type',
        field('name', $.identifier),
        optional($.type_params),
        optional(seq('=', $.type)),
        ';',
      ),

    type_params: ($) => seq('<', commaSep1($.type_param), '>'),
    type_param: ($) => $.identifier,

    var_decl: ($) => prec.dynamic(DYN.declaration, seq(varDeclHead($), commaSep1($.variable), ';')),

    // The declaration of an `if` or `switch` header that is also its condition.
    _condition_decl: ($) =>
      prec.dynamic(DYN.declaration, seq(varDeclHead($), alias($._initialized_variable, $.variable))),

    variable: ($) => seq(field('name', $.identifier), optional(seq('=', field('value', $._expression)))),
    _initialized_variable: ($) => seq(field('name', $.identifier), '=', field('value', $._expression)),

    _specifier: ($) =>
      choice('static', 'extern', 'constexpr', 'thread_local', '_Thread_local', 'register', 'inline', '_Noreturn', $.alignas),

    alignas: ($) => seq(choice('alignas', '_Alignas'), '(', $._operand, ')'),

    fn_decl: ($) =>
      seq(
        optional($._attrs),
        repeat($._specifier),
        field('return_type', $.type),
        field('name', $.identifier),
        optional($.type_params),
        $.param_list,
        choice(field('body', $.block), ';'),
      ),

    param_list: ($) => seq($._params, optional($._attrs)),

    static_assert: ($) =>
      seq(
        choice('static_assert', '_Static_assert'),
        '(',
        field('condition', $._expression),
        optional(seq(',', field('message', $.string))),
        ')',
        ';',
      ),

    attr_decl: ($) => seq($._attrs, ';'),
    macro_decl: ($) => seq(optional($._attrs), $.e_macro, ';'),

    _attrs: ($) => repeat1($.attr_spec),
    attr_spec: ($) => seq('[', '[', optional($.attr), repeat(seq(',', optional($.attr))), ']', ']'),
    attr: ($) =>
      seq(
        optional(seq(field('prefix', $.identifier), '::')),
        field('name', $.identifier),
        optional($.attr_args),
      ),
    attr_args: ($) => seq('(', commaSep($._operand), ')'),

    // 4. Expressions

    _expression: ($) =>
      choice($._postfix_operand, $.e_prefix, $.e_cast, $.e_sizeof, $.e_alignof, $.e_binary, $.e_cond),

    _postfix_operand: ($) =>
      choice(
        $.e_lit,
        $.e_path,
        $.e_paren,
        $.e_braced,
        $.e_compound,
        $.e_macro,
        $.e_call,
        $.e_index,
        $.e_slice,
        $.e_member,
        $.e_postfix,
      ),

    e_lit: ($) => choice($.number, $.char, repeat1($.string), $.true, $.false, $.nullptr),

    e_path: ($) => choice($.path, seq(alias($._path, $.path), '::', $.type_args)),

    e_paren: ($) => seq('(', $._expression, ')'),

    e_braced: ($) => seq('{', optional(trailingComma($.init_item)), '}'),
    init_item: ($) => seq(optional(seq(repeat1($.designator), '=')), field('value', $._expression)),
    designator: ($) => choice(seq('.', field('member', $.identifier)), seq('[', $._expression, ']')),

    e_compound: ($) => prec(1, seq('(', $._type_operand, ')', $.e_braced)),

    // A string or `(` directly after the name always belongs to the invocation.
    e_macro: ($) => prec.right(seq($.macro_name, optional(choice(alias(repeat1($.string), $.e_lit), $.macro_args)))),
    macro_args: ($) => seq('(', commaSep($._operand), ')'),

    e_call: ($) => seq(field('function', $._postfix_operand), $.arg_list),
    arg_list: ($) => seq('(', commaSep($._expression), ')'),

    e_index: ($) => seq($._postfix_operand, '[', field('index', $._expression), ']'),
    e_slice: ($) =>
      seq(
        $._postfix_operand,
        '[',
        optional(field('start', $._expression)),
        '..',
        optional(field('end', $._expression)),
        ']',
      ),

    e_member: ($) =>
      seq($._postfix_operand, '.', field('member', $.identifier)),

    e_postfix: ($) => seq($._postfix_operand, choice('++', '--', '!')),

    e_prefix: ($) =>
      prec.right(PREC.prefix, seq(choice('++', '--', '&', '*', '+', '-', '~', '!'), $._expression)),

    // `(a) - b` and `(a)(b)` are not casts: any other reading wins.
    e_cast: ($) =>
      prec.right(
        PREC.prefix,
        prec.dynamic(DYN.cast, seq('(', $._type_operand, ')', $._expression)),
      ),

    // `sizeof (x)[0]` and `sizeof (T){ 0 }.m` are the first form: a postfix
    // operator never applies to the second.
    e_sizeof: ($) =>
      choice(
        prec.right(PREC.prefix, seq('sizeof', $._expression)),
        // `sizeof (int) - 1` is a subtraction, not the size of a cast.
        prec(PREC.postfix, seq('sizeof', '(', $._type_operand, ')')),
      ),
    e_alignof: ($) => seq(choice('alignof', '_Alignof'), '(', $._type_operand, ')'),

    e_binary: ($) =>
      choice(
        ...[
          ['||', PREC.logical_or],
          ['&&', PREC.logical_and],
          ['|', PREC.bit_or],
          ['^', PREC.bit_xor],
          ['&', PREC.bit_and],
          ['==', PREC.equality],
          ['!=', PREC.equality],
          ['<', PREC.relational],
          ['>', PREC.relational],
          ['<=', PREC.relational],
          ['>=', PREC.relational],
          ['<<', PREC.shift],
          ['>>', PREC.shift],
          ['+', PREC.additive],
          ['-', PREC.additive],
          ['*', PREC.multiplicative],
          ['/', PREC.multiplicative],
          ['%', PREC.multiplicative],
        ].map(([operator, precedence]) =>
          prec.left(
            precedence,
            seq(field('left', $._expression), field('operator', operator), field('right', $._expression)),
          ),
        ),
        prec.right(
          PREC.default,
          seq(field('left', $._expression), field('operator', '??'), field('right', $._expression)),
        ),
      ),

    e_cond: ($) =>
      prec.right(
        PREC.cond,
        seq(
          field('condition', $._expression),
          '?',
          field('then', $._expression),
          ':',
          field('else', $._expression),
        ),
      ),

    // 5. Statements

    // At the start of a statement `{` is a block, not a braced initializer.
    block: ($) => prec(1, seq('{', repeat($._block_item), '}')),
    _attributed_block: ($) => prec(1, seq($._attrs, '{', repeat($._block_item), '}')),

    // No function is declared in a block (SPEC.md section 3).
    _block_item: ($) => choice($._statement, $.var_decl, $.type_def, $.static_assert, $.attr_decl),

    _statement: ($) => choice($._unlabeled_statement, $.labeled_stmt),

    _unlabeled_statement: ($) =>
      choice(
        $.block,
        alias($._attributed_block, $.block),
        $.return_stmt,
        $.expr_stmt,
        $.assign_stmt,
        $.empty_stmt,
        $.if_stmt,
        $.switch_stmt,
        $.while_stmt,
        $.do_stmt,
        $.for_stmt,
        $.loop_stmt,
        $.break_stmt,
        $.continue_stmt,
        $.defer_stmt,
      ),

    return_stmt: ($) => seq(optional($._attrs), 'return', optional($._expression), ';'),
    expr_stmt: ($) => seq(optional($._attrs), $._expression, ';'),
    // Assignment is a statement, never an expression (SPEC.md section 5).
    assign_stmt: ($) => seq(optional($._attrs), assignment($), ';'),
    _for_assignment: ($) => assignment($),
    empty_stmt: (_) => ';',

    if_stmt: ($) =>
      prec.right(
        seq(
          optional($._attrs),
          'if',
          $.cond_header,
          field('then', $._statement),
          optional(seq('else', field('else', $._statement))),
        ),
      ),

    cond_header: ($) =>
      seq(
        '(',
        choice(
          field('condition', $._expression),
          seq($.var_decl, field('condition', $._expression)),
          alias($._condition_decl, $.var_decl),
        ),
        ')',
      ),

    switch_stmt: ($) => seq(optional($._attrs), 'switch', $.cond_header, '{', repeat($.case_clause), '}'),
    case_clause: ($) => seq(repeat1($.case_label), repeat($._block_item)),
    case_label: ($) =>
      seq(optional($._attrs), choice(seq('case', choice(field('value', $._expression), $.case_pattern)), 'default'), ':'),
    case_pattern: ($) =>
      seq(
        '.',
        field('case', $.identifier),
        optional(seq('(', optional('*'), field('binding', $.identifier), ')')),
      ),

    while_stmt: ($) => seq(optional($._attrs), 'while', $.cond_header, field('body', $._statement)),
    do_stmt: ($) =>
      seq(optional($._attrs), 'do', field('body', $._statement), 'while', alias($._do_header, $.cond_header), ';'),
    _do_header: ($) => seq('(', field('condition', $._expression), ')'),
    for_stmt: ($) => seq(optional($._attrs), 'for', $.for_header, field('body', $._statement)),
    loop_stmt: ($) => seq(optional($._attrs), 'loop', field('body', $.block)),
    for_header: ($) =>
      seq(
        '(',
        choice($.var_decl, $.attr_decl, alias($._for_init_list, $.for_list), $.empty_stmt),
        optional(field('condition', $._expression)),
        ';',
        optional(field('step', $.for_list)),
        ')',
      ),
    for_list: ($) => commaSep1($._for_item),
    _for_init_list: ($) => seq(commaSep1($._for_item), ';'),
    _for_item: ($) => choice($._expression, alias($._for_assignment, $.assign_stmt)),

    break_stmt: ($) => seq(optional($._attrs), 'break', optional(field('label', $.identifier)), ';'),
    continue_stmt: ($) => seq(optional($._attrs), 'continue', optional(field('label', $.identifier)), ';'),
    defer_stmt: ($) => seq(optional($._attrs), choice('defer', '_Defer'), $._unlabeled_statement),
    labeled_stmt: ($) =>
      seq(
        optional($._attrs),
        field('label', $.identifier),
        ':',
        choice($.while_stmt, $.do_stmt, $.for_stmt, $.loop_stmt, $.switch_stmt),
      ),

    // 6. Modules, and the module switch of section 10

    module_decl: ($) =>
      seq(
        optional($._attrs),
        'module',
        field('name', $.identifier),
        optional($.functor_params),
        optional($.module_ascription),
        choice($.module_body, seq('=', $._module_expr, ';'), ';'),
      ),

    module_type_decl: ($) =>
      seq(
        optional($._attrs),
        'module',
        'type',
        field('name', $.identifier),
        choice($.mt_body, seq('=', $._module_type, ';')),
      ),

    using_decl: ($) =>
      seq(
        optional($._attrs),
        'using',
        choice(
          seq('module', field('module', $.path)),
          alias($._qualified_path, $.path),
          seq(alias($._path, $.path), '::', $.using_names),
        ),
        ';',
      ),
    _qualified_path: ($) => seq($._path, '::', $.identifier),
    using_names: ($) => seq('{', commaSep1($.identifier), '}'),

    module_body: ($) => seq('{', repeat($._declaration), '}'),

    functor_params: ($) => seq('(', commaSep1($.functor_param), ')'),
    functor_param: ($) => seq(field('name', $.identifier), ':', $._module_type),
    module_ascription: ($) => seq(':', $._module_type),

    _module_type: ($) => choice($.mt_path, $.mt_with, $.mt_body),
    mt_path: ($) => $.path,
    mt_with: ($) => seq($.path, $.type_bindings),
    mt_body: ($) => seq('{', repeat($._declaration), '}'),
    type_bindings: ($) => seq('<', commaSep1($.type_binding), '>'),
    type_binding: ($) => seq(field('name', $.identifier), '=', $.type),

    _module_expr: ($) => choice($.me_path, $.e_macro, $.me_apply, $.me_switch),
    me_path: ($) => $.path,
    me_apply: ($) => seq($.path, $.module_args),
    module_args: ($) => seq('(', commaSep1($.path), ')'),
    me_switch: ($) => seq('switch', '(', $._expression, ')', '{', repeat($.module_case), '}'),
    module_case: ($) =>
      seq(choice(seq('case', field('value', $._expression)), 'default'), ':', $._module_expr, ';'),
  },
});
