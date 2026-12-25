# Resolve

`Resolve.run` takes a module's own `Modules.t` and its `.clm`, and records which symbol each path in a function body stands for, in an expression or a type, and which symbol each local variable, local type and parameter has. Both are looked up by the offset a name starts at, which is unique in a file.

- A path of one name is looked up in the function's scopes, then in the module. In a longer path every name but the last is a module.
- A scope is an immutable value. A statement gives the scope after it, and only a declaration changes it.
- Types and values share one namespace, so a local variable hides a type of the same name. A type is in scope in its own definition. The types in declarations at the top level are looked up by `Interface`, not here.
- The enumerators of a type in a declaration are in the scope of the declaration, after the name that a `type` gives, and before the variables of the declaration.
- Each clause of a `switch` is a block. What the clauses before it declare is in `other_cases`, and a use of such a name is reported, as C would find it there.
- As in C23, a variable is in scope in its own initializer unless its type is inferred from it, and the parameters are in the same block as the function's body.
- Members and methods need types, and are left to the checker, as is what a `break` or `continue` names. The case in `case .c(x):` is one of the operand's type, so it is left to the checker too. The `x` is declared in the body.

`clamc -fresolve-only FILE` runs the phases up to here, and the cases in `test/cases/resolve/` run it.
