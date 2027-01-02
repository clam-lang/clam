(** A module as the argument of a functor, in the {!Symbol.Application}. *)

val of_module : Module_contents.t -> Symbol.Application.argument
(** [of_module m] is which module [m] is, and where, for messages. Neither
    depends on the alias that is written:

    {v
    module int_ord = #include "int_ord";          int_ord
    module other = int_ord;                       int_ord
    module stdio = #include "<stdio.h>";          <stdio.h>
    module sealed : Ord = int_ord;                main::sealed, in main.clm
    v}

    It raises for a module type that is written in braces, which is no module.
*)

val of_place :
  Module_contents.t Module_contents.place -> Symbol.Application.argument
(** [of_place place] is {!of_module} of the module at [place]. *)

val make :
  loaded:Module_contents.Loaded.t ->
  parameter:Module_contents.t ->
  given:Module_contents.t ->
  at:Source.Span.t ->
  Module_contents.argument
(** [make ~loaded ~parameter ~given ~at] is the argument [given] as it is
    written at [at], for the [parameter] of a functor. *)

val identity : Module_contents.argument -> Symbol.Application.argument
(** [identity argument] is what [argument] is in the application that has it. *)

val of_parameters :
  loaded:Module_contents.Loaded.t ->
  Module_contents.argument list ->
  Symbol.Application.argument Symbol.Instance_id.Map.t
(** [of_parameters ~loaded arguments] is which argument each parameter has, and
    each module in one, by the instance of the parameter. *)
