# tree-sitter-clam

A tree-sitter grammar and highlight queries for Clam (`.clm` and `.clmi`).

Node names follow the reference parser's kinds in `lib/cst/green.ml`, in snake_case (`FnDecl` is `fn_decl`, `TyName` is `ty_name`). The grammar never looks at how a name is spelled. A block item that begins with a type, a name and then `=`, `;` or `,` is a `var_decl`; anything else that starts with a name is an `expr_stmt` or an `assign_stmt` (`SPEC.md` section 3). Assignment is a statement: an `assign_stmt` is a block item, a statement, or one of the list in the first or last clause of a `for`, and `=` anywhere else is an error. `(T)x` is an `e_cast` only where nothing else parses, so `(T)(x)` is an `e_call` and `(T)-x` an `e_binary`. An operand of `sizeof`, `typeof`, `alignas` or a macro that reads as both a type and an expression is a `type_or_expr`.

## Files

- `grammar.js`: the grammar.
- `src/`: the generated parser. It is committed so that an editor can build it with a C compiler alone. Do not edit it; regenerate it.
- `queries/highlights.scm`, `queries/locals.scm`: the queries.
- `queries/indents.scm`: indents, for nvim-treesitter's `indentexpr` and zi.
- `test/corpus`, `test/highlight`: tree-sitter's tests.
- `test/accept.sh`: parses every program the reference parser accepts.

## Regenerate and test

The tree-sitter CLI (0.25 or later, for reserved words) and a C compiler are needed. The shell of `nix develop` has both.

```
cd editors/tree-sitter-clam
tree-sitter generate
tree-sitter test
./test/accept.sh
```

`editors/check_grammars.sh` does this for both grammars, as CI does, and fails if `src/` was not up to date.

`accept.sh` parses each `.clm` and `.clmi` file under `test/cases/syntax`, `test/cases/c-testsuite` and `examples/wordcount` that has no `.stderr` beside it, and fails if a tree holds an `ERROR` or `MISSING` node. Directories given as arguments are added.

## Where it differs from the reference parser

- It is a highlighter's grammar: it accepts some programs the compiler rejects, such as `struct name` with no module path, a `type` that is itself `const`, a member with no name, or a variadic function definition.
- `typedef`, `goto`, `_Atomic`, `_BitInt` and `_Generic` are plain names here, so `goto done;` reads as a declaration.
- Attribute arguments are read as a list of types and expressions, not as balanced tokens.
- A float that ends in a `.` (`1.`) is a number token and a `.` directly after it, so that `xs[1..2]` is a slice.

## Capture names

The queries use Neovim's names. The syntactic positions are: a name in type position is `@type`, a declared function `@function`, a callee `@function.call`, a parameter `@variable.parameter`, a member after `.` `@property`, a path segment before `::` and a module's name `@module`, a module type `@type`, a label `@label`, `#name` `@function.macro`. Any other name is `@variable`.

One block at the top of `highlights.scm`, marked as a naming convention, colours a bare capitalised name in an expression as a type and an all-capitals one as a constant. Delete it to highlight by position only.

Names Helix spells differently: `@module` (`@namespace`), `@property` (`@variable.other.member`), `@number` (`@constant.numeric`), `@boolean` (`@constant.builtin.boolean`), `@character` (`@constant.character`), `@string.escape` (`@constant.character.escape`), `@keyword.conditional`, `@keyword.repeat`, `@keyword.return` and `@keyword.import` (`@keyword.control.*`), `@keyword.modifier` (`@keyword.storage.modifier`). `@function.call`, `@function.method.call` and `@type.definition` are Neovim's; Helix falls back to `@function` and `@type`.

## Neovim

With nvim-treesitter (the `main` branch), in your config, with the path to this directory:

```lua
vim.filetype.add({ extension = { clm = 'clam', clmi = 'clam' } })

vim.api.nvim_create_autocmd('User', {
  pattern = 'TSUpdate',
  callback = function()
    require('nvim-treesitter.parsers').clam = {
      install_info = { path = '/path/to/clam/editors/tree-sitter-clam', queries = 'queries' },
    }
  end,
})

vim.api.nvim_create_autocmd('FileType', {
  pattern = 'clam',
  callback = function() vim.treesitter.start() end,
})
```

Then run `:TSInstall clam`, and `:TSUpdate clam` after the grammar changes.

Without the plugin: `tree-sitter build -o ~/.config/nvim/parser/clam.so` in this directory, copy `queries/*.scm` to `~/.config/nvim/queries/clam/`, and keep the `vim.filetype.add` and `FileType` parts above.

## Helix

Helix 25.07 or later is needed (the parser uses ABI 15). In `~/.config/helix/languages.toml`:

```toml
[[language]]
name = "clam"
scope = "source.clam"
file-types = ["clm", "clmi"]
comment-tokens = "//"
block-comment-tokens = { start = "/*", end = "*/" }
indent = { tab-width = 4, unit = "    " }

[[grammar]]
name = "clam"
source = { path = "/path/to/clam/editors/tree-sitter-clam" }
```

Then, in fish, build the grammar and copy the queries with Helix's capture names:

```
hx --grammar build
mkdir -p ~/.config/helix/runtime/queries/clam
cp queries/locals.scm ~/.config/helix/runtime/queries/clam/
sed -e 's/@module/@namespace/g' -e 's/@property/@variable.other.member/g' \
    -e 's/@number/@constant.numeric/g' -e 's/@boolean/@constant.builtin.boolean/g' \
    -e 's/@character/@constant.character/g' -e 's/@string.escape/@constant.character.escape/g' \
    -e 's/@keyword.modifier/@keyword.storage.modifier/g' -e 's/@keyword.conditional/@keyword.control.conditional/g' \
    -e 's/@keyword.repeat/@keyword.control.repeat/g' -e 's/@keyword.return/@keyword.control.return/g' \
    -e 's/@keyword.import/@keyword.control.import/g' \
    queries/highlights.scm > ~/.config/helix/runtime/queries/clam/highlights.scm
```

The Helix steps have not been run. The queries were checked with `tree-sitter test` and loaded with Neovim's own query parser.
