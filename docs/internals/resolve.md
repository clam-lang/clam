# Resolve

`Resolve.run` takes a module's own `Modules.t` and its `.c6`, and records which symbol each path in an expression stands for and which symbol each local variable and parameter has. Both are looked up by the offset a name starts at, which is unique in a file.

- A path of one name is looked up in the function's scopes, then in the module. In a longer path every name but the last is a module.
- A scope is an immutable value. A statement gives the scope after it, and only a declaration changes it.
- As in C23, a variable is in scope in its own initializer, and the parameters are in the same block as the function's body.
- Members, methods and the names in `case` labels need types. They are left to the checker.

`c6c resolve FILE` runs the phases up to here, and the cases in `test/cases/resolve/` run it.
