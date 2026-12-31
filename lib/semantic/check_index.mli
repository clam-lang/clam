(** What the files of one check declare and lead to, in maps, so that each step
    of a search is a lookup.

    A search for a definition takes many steps, and a highlight makes one search
    for each name that it compares. Going through all the declarations or all
    the instances of the files for each step would cost as much as the program
    for each search. So these are found once for each check, the first time that
    a search asks, and a {!Workspace} keeps them. Only the queries of [Semantic]
    use this module. *)

type t

val make : Driver.analysis -> t
(** [make analysis] is the index of the files of [analysis]. Nothing is found
    until it is asked for. *)

val instances : t -> Instances.index
(** [instances t] is the modules that the files make, as {!Instances.in_files}
    finds them. *)

val module_types : t -> Module_types.index
(** [module_types t] is the module types that the files write, as
    {!Module_types.index} finds them. *)

val declared : t -> Symbol.t -> (Driver.file * Source.Span.t) list
(** [declared t symbol] is each name that declares [symbol] outside of
    functions, in the order of the files and then of the text. *)

val files_of_module : t -> Symbol.Module_id.t -> Driver.file list
(** [files_of_module t module_id] is the files of the module [module_id] that
    the check read: its [.clmi], its [.clm], or both, in the order of the files.
*)

val written_functors : t -> Symbol.Application.functor_ -> Functors.t list
(** [written_functors t functor_] is each place where [functor_] is written, as
    {!Functors.in_files} finds them. *)

val declared_in_function : t -> Symbol.t -> Source.Offset.t option
(** [declared_in_function t symbol] is where the root of the check declares
    [symbol] in a function, as a variable or a parameter. *)

val token_starting_at :
  t -> Driver.file -> Source.Offset.t -> Cst.Node.token option
(** [token_starting_at t file offset] is the token of [file] that starts at
    [offset], which is one of the files of the check. *)

val beside_interface : t -> Instances.beside
(** [beside_interface t] is what the root of the check, a [.clm], defines the
    modules and the functors of its interface as. *)

val in_module_type : t -> Driver.file -> Source.Offset.t -> bool
(** [in_module_type t file offset] is whether [offset] is in the braces of a
    module type in [file], as {!Module_type_bodies.holds} says. *)

val local_type : t -> Symbol.t -> Ty.t option
(** [local_type t symbol] is the type of [symbol], a parameter or a variable
    that the root of the check declares in a function, as {!Locals.types} gives
    it. The types of all of them are found once, the first time that one is
    asked for. *)
