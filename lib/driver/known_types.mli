(** The types that the driver gives each file that it reads: those of every
    module and every import of C headers read so far in the check, and the
    prelude. Each is added once, so this costs as much as all of them together,
    and not that for each file.

    A file can only name what it reaches: the modules that it includes, those
    that they include, and so on, and the imports of C headers of all of these.
    It finds a type of Clam by its symbol, and the symbols of a module are its
    own. So the types of a module that it does not reach are never looked at,
    and what it finds is the same as if it had been given only what it reaches.
    OCaml does the same: it keeps one table of the interfaces that were loaded,
    and a file finds one by the name of its module.

    The bodies of C structs are the exception, as all imports have one symbol
    for a struct ([c_headers.md], "A file knows the bodies of structs that its
    own headers define"). A file knows the body only if an import that it
    reaches gives it:

    {v
    declares.h    struct s;
    defines.h     struct s { int x; };

    a.clmi        module h = #include "declares.h";    struct s has no body
    b.clmi        module h = #include "defines.h";     struct s has one
    main.clm      includes a and b                     struct s has one
    v}

    So each module keeps the structs that the imports that it reaches name and
    give no body. It takes those of its own imports and of the modules that it
    includes, and leaves out each that an import it reaches gives. For a file,
    the body of each struct that is left is taken out ({!of_file}). Most such
    structs have no body anywhere, as `sqlite3` in `sqlite3.h`, and then no
    import is looked for. Whether a module reaches an import that gives a body
    is found when it is first asked, and kept.

    A function of a C header is the other exception. It has a `restrict` on a
    parameter only where every declaration has it, and a parameter that is never
    null where one of them says so. The symbol is again one for all imports. So
    a file gets it as the imports that it reaches declare it, joined with
    [C_headers.join_values]:

    {v
    strict.h      int first(int *restrict out);
    plain.h       int first(int *out);

    strict.clmi   module h = #include "strict.h";   first has the restrict
    plain.clmi    module h = #include "plain.h";    first has none
    checked.clmi  includes strict                   first has the restrict
    main.clm      includes strict, plain, checked   first has none
    v}

    The table of all that was added has the join of every import. It is also the
    answer for a file wherever the imports agree, which they nearly always do. A
    function that two imports disagree on in this is contested, and is found
    anew for each file: joined over the imports that the file writes, and the
    modules that it includes. What a module reaches of a contested function is
    found when it is first asked, and kept, as the imports that it reaches were
    all added before it. So a file costs one look at each of its imports and
    includes for each contested function. *)

type t

type reach = {
  imports : C_headers.header_module list;
      (** those that the file writes, in any order *)
  includes : Symbol.Module_id.t list;
      (** the modules that the file includes, which must have been added *)
}
(** What a file reaches of itself. What those modules reach is added to it. *)

val create : prelude:Interface.t -> t
(** [create ~prelude] has the types of [prelude] and nothing else. *)

val add_import : t -> C_headers.header_module -> unit
(** [add_import t import] adds the types of [import], if it was not added
    before. A function whose parameters an import added before gives another
    `restrict`, or another mark for null, becomes contested. *)

val add_module : t -> Symbol.Module_id.t -> Interface.t -> reach -> unit
(** [add_module t id own reach] adds the types [own] of the module [id], whose
    file reaches [reach]. A module is added once, after the modules that it
    includes and its imports. *)

val of_file : t -> reach -> Interface.t
(** [of_file t reach] is the types for a file that reaches [reach]: all that was
    added, without the body of each struct that an import in [reach] names and
    none gives, and with each contested function as the imports in [reach]
    declare it. *)

val of_module : t -> Symbol.Module_id.t -> Interface.t
(** [of_module t id] is {!of_file} for the file of the module [id], which was
    added. *)

val reached : t -> reach -> Interface.t
(** [reached t reach] is the types of only what [reach] reaches, and the
    prelude. It joins them for each call, so it costs as much as they do. It is
    for the `.clm` of a module that has a `.clmi`, as [Interface.read] goes
    through all the types that such a file is given.

    It has the body of a C struct only if an import in [reach] gives it, and a
    function of a C header has the parameters that the declarations in [reach]
    give it, as in {!of_file}. *)

val reached_by_module : t -> Symbol.Module_id.t -> Interface.t
(** [reached_by_module t id] is {!reached} for the file of the module [id],
    which was added. It is for the check of the functors of another module, as
    [Check] and [Lower] go through all the structs that they are given. *)
