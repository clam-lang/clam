/**
 * Tree-sitter grammar for the text of Core, as `clamc --emit-core` writes it
 * (lib/core_text). It is Clam's grammar and the few things that only Core has.
 */

/// <reference types="tree-sitter-cli/dsl" />
// @ts-check

const clam = require('../tree-sitter-clam/grammar.js');

module.exports = grammar(clam, {
  name: 'clam_core',

  // A member of a C struct can have a keyword of Clam for its name.
  reserved: { member: (_) => [] },

  rules: {
    // `%4` is a local that the compiler made. A name that several things have is
    // followed by a number: `x%1`, `f#0`, `Pair@46`. No space is before it. For a type
    // in a functor the arguments follow, as `Cell@30<ints,<stdio.h>>`. A struct of a C
    // header has in parentheses where it is: `struct@(tag shape.0)`, `Size@(item.h:120)`.
    // An argument is written by how it is made, `Set@284<main::map(main::ints)::down>`,
    // with a number for what is far inside: `Set@284<a(b(c(d(#5d41402a))))>`. The name of a
    // file can have spaces and brackets in it.
    identifier: (_) =>
      /[A-Za-z_][A-Za-z0-9_]*([%#][0-9]+|@[0-9]+(<([^<>\n]|<[^<>\n]*>)*>)?|@\(([^()\n]|\([^()\n]*\))*\))?|%[0-9]+/,

    _declaration: ($, original) => choice(original, $.import_decl),

    import_decl: ($) =>
      seq('import', optional($._attrs), $.type, field('name', $.path), optional($.param_list), ';'),

    // `extern::f` is a C symbol, `header::f` is from a C header, and so is the type
    // `<C>::Point@(h.h:8)`.
    _path: ($, original) =>
      choice(original, seq(alias('extern', $.identifier), '::', $.identifier), $._c_type_path),
    _c_type_path: ($) => seq(alias('<C>', $.identifier), '::', $.identifier),

    // The definition of a type can be of one from another module, or from C. One
    // that is hidden there has no members here: `type Total = struct;`.
    type_def: ($, original) =>
      choice(
        original,
        seq('type', choice(alias($._qualified_path, $.path), alias($._c_type_path, $.path), $.ty_tag), '=', $.type, ';'),
        seq('type', choice(field('name', $.identifier), alias($._qualified_path, $.path), alias($._c_type_path, $.path), $.ty_tag), '=', $._kind, ';'),
      ),
    _kind: (_) => choice('struct', 'union', seq('enum', 'union')),

    // A function or a variable has its module before it when others have its name.
    fn_decl: ($, original) => choice(original, seq($.type, $._qualified_name, $.param_list, $.block)),
    variable: ($, original) =>
      choice(
        original,
        seq($._qualified_name, '=', $._expression),
        seq(field('name', $.identifier), '=', $.read_volatile),
      ),
    _qualified_name: ($) => field('name', alias($._qualified_path, $.path)),
    read_volatile: ($) => seq('read volatile', field('place', $._expression)),

    assign_stmt: ($, original) =>
      choice(original, seq('write volatile', original)),

    // `cu"hi"` is to `u"hi"` what `c"hi"` is to `"hi"`: a pointer to the text.
    string: (_, { members: [prefix, ...rest] }) =>
      seq(choice(prefix, 'cu8"', 'cu"', 'cU"', 'cL"'), ...rest),

    // `p->a` is exactly `(*p).a`.
    e_member: ($) =>
      seq($._postfix_operand, choice('.', '->'), field('member', reserved('member', $.identifier))),

    // `alignas(16) struct desc* p` is a pointer to what is at a multiple of 16. So it
    // is a part of a type here, and not of a declaration.
    qualifier: ($, original) => choice(original, $.alignas),
    _specifier: (_, { members }) => choice(...members.filter(({ name }) => name !== 'alignas')),
    member: (_, { members: [attributes, , ...rest] }) => seq(attributes, ...rest),

    // A block can have a label, for the `break` that leaves it.
    labeled_stmt: ($, original) =>
      choice(original, seq(field('label', $.identifier), ':', $.block)),
  },
});
