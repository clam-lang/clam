(** The types that every module has without an include, such as `size_t`:

    {v
    size_t count(int[] xs) {
        return xs.len;
    }
    v}

    There is no `size_t` in this file or in one that it includes, so the name is
    found here. The names are in a scope around every module, so a declaration
    can shadow one: after `type size_t = int;` the name means an `int`. *)

val find : string -> Symbol.t option
(** [find name] is the type of the prelude with that name, or [None]. *)

val types : Target.t -> (Symbol.t * Integer.t) list
(** [types target] is every type of the prelude, with the integer type that the
    C headers of [target] give it. They are not the same everywhere: `int64_t`
    is a `long` on Linux and a `long long` on macOS. The symbols are the ones
    that {!find} gives. *)
