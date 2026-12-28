(** What starts with `module` or `using`. This program has each form:

    {v
    module type S { type T; }          ModuleTypeDecl
    module a : S { type T = int; }     ModuleDecl, with a ModuleBody
    module f(p : S) { p::T x; }        ModuleDecl, with FunctorParams: a functor
    module b = f(a);                   ModuleDecl, bound to a module expression
    using b::x;                        UsingDecl, for one name
    using a::{T};                      UsingDecl, for the names in the braces
    using module a;                    UsingDecl, for every name of a
    v}

    What is in the braces is read by [Decl], as a file is. So the parser accepts
    any declaration in a module type, and a later phase says which are allowed.

    {1 Module expressions}

    What is after the `=` is a module and not a value, and has a grammar of its
    own:

    {v
    a::b                               MePath
    f(a)                               MeApply, a functor applied to modules
    #include "a"                       EMacro
    switch (1) {                       MeSwitch, which selects one of its cases
        case 1: #include "a";
        default: #include "b";
    }
    v}

    {1 Other languages}

    Much here looks like OCaml or C++ and is written another way. The spellings
    of those are recognised, and the message says what to write:

    {v
    module m = struct { };    write the body in braces after the name
    module m = a.b;           `::` and not `.` between the names
    using m;                  `using module m;`, or `using m::name;`
    module f(S p) { }         `p : S`, the name first
    v} *)

module Make
    (_ : Grammar_intf.TYPES)
    (_ : Grammar_intf.EXPR)
    (_ : Grammar_intf.DECL) : Grammar_intf.MODULES
