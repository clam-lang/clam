(** A module as the argument of a functor, in the {!Symbol.Application}. *)

val of_module : Module_contents.t -> Symbol.Application.argument
(** [of_module m] is which module [m] is, and its name for messages. Neither
    depends on the alias that is written:

    {v
    module int_ord = #include "int_ord";          int_ord
    module other = int_ord;                       int_ord
    module stdio = #include "<stdio.h>";          <stdio.h>
    module sealed : Ord = int_ord;                main::sealed, in main.clm
    v}

    It raises for a module type that is written in braces, which is no module.
*)
