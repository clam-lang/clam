# C backend and driver

## C backend

`C_backend.emit` writes a module as C23 for a debug build. The other two modes are not implemented.

- A name in a module becomes `c6_<module>_<hash>_<name>`, where the hash is of the absolute path of the module's file. The C therefore differs between checkouts. An `extern` name is written as it is. A struct's tag ends in the offset of its body instead, with an `i` or an `m` for the file it is in, so every module that uses the struct gives it the same tag. A member is known by its index.
- Arithmetic that is checked calls a function such as `c6_add_int`, one for each operator and integer type, defined at the top of every file (`Prelude.text`). It calls `c6_fail` when the check fails, which is in a file of its own (`Prelude.runtime`), because its C headers could conflict with a program's `extern` declarations. Each call of a checking function has the line and column of the operator, and `c6_file` at the top of the file names the source.
- Arithmetic on every integer type goes through these functions, except `&`, `|` and `^`. Their result is converted back to the type, so C's promotions do not show. Unsigned ones wrap.
- `Prelude.runtime` is preceded by `static_assert`s that C's types are those of `Target`, so that a mismatch stops the C compiler.
- When both operands of an operator fail a check, C decides which one is reported.
- The program's C `main` is generated and calls the root module's.

## Driver

`c6c build` checks the root, then each module that it includes, directly or not, and reports every error. If there are none it writes the C files to a temporary directory and runs `cc -std=c23` on them once. Strict aliasing is off, as the language has no such rule.

`c6c run` builds into a temporary directory and runs the program. Its exit status is the program's, or 128 and the signal's number if a signal stops it: 134 for a failed check.
