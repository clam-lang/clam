# tree-sitter-clam-core

A tree-sitter grammar for the text of Core, as `clamc --emit-core` and the `.clmcore` files in `test/cases/codegen` have it. It extends the grammar and the queries of `../tree-sitter-clam`.

Only these are not in Clam:

- `%4`, `x%1`, `f#0`, `Pair@46`, `Cell@30<ints>` and `Cell@30<lib::pair(ints, longs)>` are names. In `a % 4` there are spaces around the operator.
- `struct@(tag shape.0)` is a name too, of a struct of a C header that has none: the first thing in `struct shape`. `Size@(item.h:120)` is one by its place in a file.
- `import int extern::putchar(int);`. `extern::` is a C symbol, `header::` is something from a C header.
- `l1: { ... }`, a block that `break l1;` leaves.
- `p->a`, which is exactly `(*p).a`.
- `cu8"hi"`, `cu"hi"`, `cU"hi"` and `cL"hi"`, which are pointers to the text of `u8"hi"`, `u"hi"`, `U"hi"` and `L"hi"`, as `c"hi"` is to that of `"hi"`. Where `wchar_t` is `unsigned int`, as on Linux on arm64, `L"hi"` gives `cU"hi"` too. An escape is always one element, so a surrogate is `\U0000D800`.
- `type Total = struct;`, a struct that another module hides, whose members are not needed.
- `int %1 = read volatile x;` and `write volatile x = 1;`.

After a change to `grammar.js` here or in `../tree-sitter-clam`, or to `lib/core_text`:

```
cd editors/tree-sitter-clam-core
tree-sitter generate
tree-sitter test
./test/accept.sh
```

`editors/check_grammars.sh` does this for both grammars, as CI does, and fails if `src/` was not up to date.

`accept.sh` parses every `.clmcore` file under `test/cases/codegen`.

## Neovim

Set up `clam` first, as in `../tree-sitter-clam/README.md`: the queries here inherit from it. Then:

```lua
vim.filetype.add({ extension = { clmcore = 'clam_core' } })

vim.api.nvim_create_autocmd('User', {
  pattern = 'TSUpdate',
  callback = function()
    require('nvim-treesitter.parsers').clam_core = {
      install_info = { path = '/path/to/clam/editors/tree-sitter-clam-core', queries = 'queries' },
    }
  end,
})
```

and run `:TSInstall clam_core`.
