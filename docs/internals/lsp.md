# Language server

`clam-lsp` (`lib/lsp`, `bin/clam-lsp`) serves one editor over standard input and output, with `linol`. It has diagnostics, hover, and going to a declaration, a definition or an implementation, which is the same as the definition. Messages are handled one at a time.

- On every change each open file is checked again with `Driver.analyse`, as any of them can include the one that changed. Nothing is kept from the check before, so C headers are read again too.
- They are also checked again when a `.clm`, `.clmi` or `.h` changes on disk, unless it is open. A client that can watch files is asked to (`Server.watch_files`), and with any other a change on disk is seen at the next change in the editor. The client decides which directories it watches, which is usually the workspace.
- `Driver.analyse` checks one `.clm` or `.clmi`, and gives what it found even when the file has errors. The driver reads a file that is open in the editor from there and any other from disk, so a file need not be saved.
- Only a file's own diagnostics are published for it. A failure outside the language is one at the start of the file. So is an exception, which is a mistake in the compiler: it is logged, and the other files are still checked.
- `Cursor` finds what the name at an offset stands for: a name declared in a function (`Resolve.definition`), one declared at the top level (`Declarations`), or a path. `Resolve` has the paths in functions and initializers, and `Modules.lookup` finds the types in declarations at the top level. `Modules.modules_along` gives the modules that a path goes through. Anywhere in `module m = #include "m";` stands for the module, and so does the last name in `module m = a::b;`.
- `Declarations` finds the names at a file's top level by symbol, since a `Modules.t` has no positions.
- A declaration is looked for in the interfaces first, and a definition in the code. A check reads only the interfaces of other modules, so `Document.implementation` analyses the `.clm` of one when a definition in it is asked for. A module's symbols are numbered the same each time it is read, so the symbol is found there by its id. What the `.clm` does not have, as a type with a body in the `.clmi`, is defined in the `.clmi`.
- What a C header declares is found in `header_places` of the analysis, and a module of C headers goes to each header it names (`Modules.header_files`). A place there is an offset, so `Definition` reads the header to find the line. It gives the start of the name only, as a macro can declare a name that is not written there.
- A place is given by the URI that the client has for its file, if that is open, and otherwise by the URI of the canonical path (`Document.uri_of`).
- `Text_pos` converts positions, which count bytes if the client offers UTF-8 and otherwise UTF-16 code units.

Not there yet: noticing a change on disk to a C header with an extension other than `.h`, members and cases, hover for a type or an enumerator declared in a function, the place of a C name that is not implemented, and options such as `-I` and `-D`.
