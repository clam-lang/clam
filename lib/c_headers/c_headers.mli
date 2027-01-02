(** Turns an `#include` of C headers into a module that Clam code can use.

    Clang reads the headers ({!Clang}), and this library makes a Clam symbol and
    a Clam type of each declaration. The bodies of functions and the texts of
    macros are not translated: the C that we generate includes the header and
    uses its names.

    {1 A walkthrough}

    This is `point.h`:

    {v
    struct point { int x; int y; };
    int distance(struct point from, struct point to);
    int* clock_now(void);
    double _Complex rotate(double _Complex z);
    #define LIMIT (3 + 4)
    #define NOW clock_now()[0]
    #define SQUARE(x) ((x) * (x))
    v}

    and this program uses it:

    {v
    module geo = #include "point.h";

    int main() {
        struct geo::point origin = { 0, 0 };
        struct geo::point p = { 3, 4 };
        geo::NOW = 5;
        return geo::distance(origin, p) + geo::LIMIT;
    }
    v}

    {!import} gives the module `geo`. Each line of the header becomes something
    else in it:

    {v
    in the header     in the module geo
    ----------------  ------------------------------------------------------
    struct point      a tag, for a struct with the members int x and int y
    distance          a function: int(struct point, struct point)
    clock_now         a function: int*?(), as any C pointer can be null
    rotate            not implemented: a use of it is an error
    LIMIT             a constant: the int 7
    NOW               an expression that is a place, evaluated at each use
    SQUARE            nothing, but the module knows why
    v}

    So the `return` adds a plain 7, and the C for the assignment has the macro
    `NOW` in it.

    {1 What cannot be used}

    A header can have declarations that Clam has no type for yet. That is no
    error until one is used, or else hardly any header of the system could be
    included:

    {v
    module geo = #include "point.h";

    int main() {
        return geo::SQUARE(2) + geo::rotate(1);
    }
    v}

    {v
    error: cannot use `SQUARE`, a macro with parameters
    error: `rotate`, which uses the C type `_Complex double`, is not
           implemented yet
    v}

    {1 How a macro gets a type}

    C does not say what a macro is: it is a text that replaces a name. So the
    headers are read twice. The second time, lines that use the macro come after
    them, and what clang says about those lines answers the question:

    {v
      point.h --- first reading ---> declarations, and the names of macros
                                                         |
                                     a few lines of C for each: "probes"
                                                         |
      point.h + probes --- second reading ---> is each line valid?
                                               what are its type and value?
    v}

    For `LIMIT`, the first of these lines is

    {v void clam_value_0(void) { __auto_type clam_value = (LIMIT); } v}

    where the variable gets the type `int` and the value 7. The other lines, and
    what each tells, are in `docs/internals/c_headers.md`. *)

type t
(** What the headers read so far declare.

    All imports share one set of names, as all C files of a program do: if two
    modules include `<stdio.h>`, `printf` is one function and `FILE` one type.
    There is one [t] for each module that is compiled, and [import] adds to it.
*)

(** What reading headers found, kept from one {!t} to the next. A language
    server has one, as it checks the same files again at each change, and each
    `#include` of a system header takes clang tens of milliseconds. A reading is
    done again when a file that clang read for it has changed. *)
module Cache : sig
  type t

  val create : unit -> t
end

(** Which macros {!import} finds the type and the value of. Clang takes longer
    for that than for all the rest of a header, and nearly all macros of a
    system header are its own: `<stdio.h>` has about 180 that are not empty, and
    all but 13 have a name with a `_` in front, which C reserves. *)
type macros_asked_about =
  | Every of Cache.t option
      (** all of them, as an editor can list them. With a cache, {!import} takes
          from it what an earlier {!t} read in the same order, and puts in it
          what it reads. What the [t] has is then the same as if it had read all
          of that itself. *)
  | Likely_to_be_used
      (** not one with a `_` in front, unless {!note_names} was given its name
          before the import. What is skipped is in no module, so a program that
          names it has to be checked again with [Every]. *)

val create : macros_asked_about -> project_root:Path.t -> t
(** [create macros ~project_root] has read no headers, and will ask about
    [macros]. [project_root] is absolute and without symbolic links, as for
    {!Symbol.Header_id.make}. *)

type noted =
  | Nothing_missing
  | Names_skipped_macro
      (** an import before this skipped a macro with one of the names, so its
          module is not what the program has to see *)

val note_names : t -> string Seq.t -> noted
(** [note_names t names] says that a file of Clam has [names] in it. Each file
    has to be noted before anything in it is looked up:

    {v
    main.clm    module c = #include "<stdio.h>";    `__GLIBC__` is skipped
                module lib = #include "lib";
    lib.clm     module c = #include "<stdio.h>";
                int version = c::__GLIBC__;         Names_skipped_macro
    v}

    Any name counts, whatever it stands for there. So a macro that is skipped is
    one that no path in the program can lead to. *)

type configuration = {
  include_paths : Path.t list;  (** as `-I` gives them, looked in first *)
  system_paths : Path.t list;  (** where the C compiler looks by itself *)
  defines : string list;  (** as in {!C_include.t} *)
}
(** Where headers are found, and the macros that are defined before them. *)

val with_unit :
  ?others:(Path.t * string) list ->
  configuration ->
  macros:Clang.macros ->
  warnings:string list ->
  path:Path.t ->
  string ->
  ('unit. 'unit Clang.unit_ -> 'a) ->
  'a option
(** [with_unit ?others configuration ~macros ~warnings ~path text read] is
    {!Clang.with_unit} with the options that let [text] include the headers.
    [warnings] are more options, which say what clang warns about, such as
    [-Wformat].

    The [defines] of [configuration] are not used: [text] has to have them as
    `#define` lines, as {!C_include.include_lines} writes them. *)

(** Which module has an `#include`: the one that is compiled, in its `.clm` or
    its `.clmi`, or another one that was read for it. *)
type importer = Compiled_module | Other_module

type header_module = {
  headers : C_include.t;
      (** as the first import of these files wrote them. Two imports with the
          same [headers] are one module. *)
  names : Modules.t;
  types : Interface.t;
      (** of what the headers declare, and the values of the constants. A
          {!Modules.t} only has the names. *)
  without_body : Symbol.Body_id.Set.t;
      (** the structs and unions that the headers name and give no body *)
  digest : Digest.t;
      (** a hash of the fields above. Two modules with the same one are the
          same, so a module of Clam that imports these headers can be kept as
          long as its import gives one with the same [digest]. It is made once,
          when the headers are read. *)
}
(** The module of an `#include` of C headers.

    Its [types] are those of its own headers, whatever other imports read. A
    struct that they only declare has no body there, as in a C file that
    includes only them, also if an earlier import defined it:

    {v
    h1.h     struct s;
    h2.h     struct s { int x; };

    module one = #include "h1.h";     struct one::s has no body, and is in
                                      without_body
    module two = #include "h2.h";     struct two::s has one
    v}

    It is still one type, [struct s], in both. A function, a variable or a
    struct that an earlier import declared too is as that one has it, but a
    function has a `restrict` on a parameter where this import's own
    declarations have it, whatever other imports declare:

    {v
    plain.h     int f(int *out);
    strict.h    int f(int *restrict out);

    module p = #include "plain.h";      p::f is an int(int*?)
    module s = #include "strict.h";     s::f is an int(int*? restrict)
    v}

    A file that reaches both joins them with {!join_types}. *)

val import :
  t ->
  configuration ->
  importer ->
  directory:Path.t ->
  string list ->
  (header_module, string list) result
(** [import t configuration importer ~directory names] is the module of the
    headers [names], read together in that order. `"point.h"` is named
    [point.h], and `"<stdio.h>"` is named [<stdio.h>], with its brackets. One
    with no brackets is looked up in [directory] first. What the [importer] is
    only matters for {!as_compiled_module_wrote} and {!in_order_of_imports}.

    The result is an [Error] if clang cannot read a header, or if one declares a
    name in another way than the headers of an earlier import. Its strings say
    what is wrong, each as one note of a diagnostic:

    {v
    error: failed to read C headers
      = note: `struct pair` is declared differently by the headers before it
    v}

    Headers that were read before, in the same order, are the module from then,
    also if another path leads to the same files. That is an [Error] if a header
    includes other files by the new path. *)

val join_types : Interface.t -> Interface.t -> Interface.t
(** [join_types earlier later] is the types of [earlier] and [later] together,
    where [later] has those of an import. A value that both have is
    {!join_values} of the two. Otherwise what [earlier] has counts. *)

val join_values : Interface.value -> Interface.value -> Interface.value
(** [join_values earlier later] is one value of a C header as two imports
    declare it. A function has a `restrict` on a parameter only where both have
    it, and a parameter or a result that is never null where one of them says
    so, as in the headers of one import:

    {v
    strict.h     int f(int *restrict out);
    plain.h      int f(int *out);

    module s = #include "strict.h";     s::f is an int(int*? restrict)
    module p = #include "plain.h";      p::f is an int(int*?)
                                        together, f is an int(int*?)
    v}

    Otherwise it is [earlier]. It raises if the two disagree in more than these,
    as {!import} gives an [Error] for such an import. *)

val promises_agree : Interface.value -> Interface.value -> bool
(** [promises_agree a b] is whether two imports give a value of a C header the
    same `restrict` on each parameter, and the same parameters and results that
    are never null, also in a function that a parameter or the result points to.
    If it is false, {!join_values} can differ from both. It is true for a value
    that is not a function. *)

val in_reading_order : t -> C_include.entity list -> C_include.entity list
(** [in_reading_order t entities] is [entities] in the order in which their
    declarations were first read in this check: the imports in the order in
    which the check read them, and in each, the declarations in the order of the
    text that clang read. The C of a module includes the headers in this order,
    and {!check_compatible} reads them so:

    {v
    main.clm    module size = #include "size.h";     read first
                module room = #include "room.h";     then this one

    main.c      #include "size.h"
                #include "room.h"
    v}

    Symbols of C have no order of their own, as each is known by its key. It
    raises if an entity was not read in this check. *)

val as_compiled_module_wrote : t -> C_include.entity -> C_include.entity
(** [as_compiled_module_wrote t entity] is [entity] with its headers as the
    module that is compiled wrote them. If it includes them by two paths, that
    is the first. If it does not include them, they stay as they are, which is
    as the first module that was read with them wrote them.

    {v
    page.clm    module item = #include "ui/link.h";       a link to inc/item.h
    main.clm    module page = #include "page";
                module item = #include "inc/item.h";
    v}

    In `main`, a function of `item` has the headers of the import in `page`,
    which was read first. But the C of `main` includes `inc/item.h`, and does
    not change with what `page` writes. *)

val check_compatible :
  configuration ->
  root:Path.t ->
  C_include.entity list ->
  (unit, string list) result
(** [check_compatible configuration ~root entities] checks that one C file can
    include all the headers that [entities] need. A module of ours becomes one C
    file, so its imports meet there, though each was read alone.

    That can fail when each header is fine by itself. Say `units.h` has `#define
    UNIT 2`, and `tools.h` has an `#error` if `UNIT` is defined. A module that
    uses a function of each gives

    {v
    error: the C headers that this module uses conflict
      = note: tools.h:2: "UNIT is already defined"
    v}

    It is also an [Error] when one of [entities] would mean something else
    there: a function that takes a struct with other members, a `static` one
    with another body, or a macro with another expansion.

    [root] is the directory that the paths of the headers are from, as for
    {!C_include.include_all}. With fewer than two imports there is nothing to
    check, and the headers are not read. *)

val files : t -> Path.t list
(** [files t] is every header read so far, with those that other headers
    include. A build compiles the module again when one of them changes. *)

type places = {
  declared : C_include.place;  (** the first time *)
  defined : C_include.place option;  (** if the headers have its definition *)
}
(** Where a name of a header is. For `struct point;` on line 1 and
    [struct point { int x; };] on line 5, [declared] is on line 1 and [defined]
    on line 5. *)

val places : t -> places Symbol.Map.t
(** [places t] is where each name in the modules given so far is, for an editor
    to go to. If a macro of the header writes the declaration, that is where the
    macro is used. *)

val header_of_struct : t -> Symbol.Body_id.t -> Symbol.Header_id.t option
(** [header_of_struct t id] is the header that has the definition of [id], a
    struct or a union. If several have it, that is the first one that was read.
    It is [None] for a struct of Clam, and for one whose members are not known.
    {!Symbol.Body_id.file} is not enough for a message about the definition: a
    struct with a tag is one type for all headers, so it names none there. *)

val in_order_of_imports : t -> C_include.entity list -> C_include.entity list
(** [in_order_of_imports t entities] is [entities] in the order in which the C
    of the module that is compiled includes their headers. With

    {v
    module info = #include "info.h";         1
    module lib = #include "lib";             lib.clmi includes "size.h": 3
    module stat = #include "<sys/stat.h>";   2
    v}

    it is the order of the imports of the module itself, whatever it uses first,
    and then those of other modules, as they were read. A header can depend on
    the ones before it: <sys/stat.h> has [#define st_mtime st_mtim.tv_sec]. *)

val struct_in_c : t -> Symbol.Body_id.t -> C_include.struct_ option
(** [struct_in_c t id] is how the C of a module writes the struct [id] and its
    members, once a header with it is included. It is [None] for a struct that
    no header has. *)

val headers_with_struct :
  t -> Symbol.Body_id.t -> included:C_include.Set.t -> C_include.entity option
(** [headers_with_struct t id ~included] is what the C has to include to know
    the members of the struct [id], or [None] if no header that was read defines
    it.

    Several imports can have it, as `struct point` in `"point.h"` and in
    `"shape.h"`, which includes that. One that is among [included] is best, as
    it adds nothing. Else it is one that the module itself has, if there is any.
*)

val macros : t -> String.Set.t
(** [macros t] is the name of each macro without parameters in the headers read
    so far, also of those that no Clam code can use. *)

val have_been_read : t -> bool
(** [have_been_read t] is whether there was any {!import} so far. *)
