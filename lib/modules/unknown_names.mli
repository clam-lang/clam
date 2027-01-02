(** What is not known of a module whose definition is wrong.

    {v
    lib.clmi    module type Shape { int area(); int sides(); }
                module s : Shape;
    lib.clm     module square = #include "square";
                module s = square;                `square` has no `sides`
                int f() { return s::width(); }    but it has a `width`
    v}

    After the error for `s`, it stays what the interface declares, which has no
    `width`. But that is no second mistake: `s::width` is right once `s` is. *)

open Module_contents

val add_from : loaded:Loaded.t -> t -> t -> t
(** [add_from ~loaded implementation declared] is [declared] with each name that
    only [implementation] has as [Unknown], so that a use of it is not reported.
    In the example it is `s` with an unknown `width`. A module that both have
    gets the unknown names of the one in [implementation]. *)

val with_any_name : loaded:Loaded.t -> t -> t
(** [with_any_name ~loaded declared] is [declared], in which each name that it
    does not have is [Unknown], for one that is defined as nothing that is
    known:

    {v
    module s = #include "missing";
    int f() { return s::width(); }            `missing` could have a `width`
    v} *)
