(** What the names of an application are in the program, for `Mono`. `Check`
    does not need it.

    {v
    module cell(elem : Ord) {
        type Cell = struct { elem::Key key; };
        module order : Ord = elem;
        int checks = 0;
    }
    module a = cell(int_ord);
    v}

    {!becomes} is for the body of `cell`, from which `Mono` makes the code of
    `a`: it says what to write in the place of each name there. {!realized} is
    for whoever uses `a`: it says what each name of it stands for.

    {v
    in the body of cell                       in the place of it
    elem::Key          becomes           ->   int
    checks             becomes           ->   a::checks
    order::compare     becomes           ->   a::order::compare
                                                     |
    of a                                             v   realized
    a::order::compare                    ->   int_ord::compare
    a::checks                                 is made by the application
    v} *)

open Interface_intf.Types

val becomes :
  abstract:(Symbol.t -> bool) ->
  arguments:realized ->
  Modules.application ->
  realized
(** [becomes ~abstract ~arguments application] is what each name in the body of
    the functor is in [application]. [arguments] has what each name of a
    parameter is in the argument. [abstract] is whether a type of the body is
    only known by its name, as the `Key` of [order]. *)

type in_functors
(** What the modules inside the bodies of functors stand for. *)

val in_functors : realized -> in_functors
(** [in_functors realized] is the part of [realized] that is about modules such
    as [order]. It is made once for all applications of a file. *)

val realized :
  in_functors -> becomes:realized -> Modules.application -> realized
(** [realized in_functors ~becomes application] is what each name of the module
    that [application] makes stands for. *)
