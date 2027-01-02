(** Finds the names that can be written where the cursor is, after the `::` of a
    path. See [docs/internals/semantic.md], "A completion asks the compiler with
    a name that nothing has".

    The cursor is at the [|], in a file that is not finished:

    {v
    // shape.clmi
    type Point = struct { int x; int y; };
    int sum(Point* p);
    // main.clm
    module shape = #include "shape";
    int f(shape::Point* p) {
        return shape::su|;              Point and sum, to replace `su`
    }
    v}

    It checks the text in memory once more, with a name in the place of `su`
    that the file has nowhere else:

    {v     return shape::completion_0; v}

    The compiler does not find that name, but it finds `shape` on the way, as
    for any path. So what `shape` stands for there comes from the lookup that
    the compiler makes, and the names are those that the lookup of the last name
    would find in it, each as it is called there: both `COUNTER` and `counter`
    for a C header with `int counter;` and `#define COUNTER counter`. Those that
    are an error to write at the cursor are left out, as {!at} says. *)

type kind =
  | Entity of Modules.entity_kind
      (** a function, a variable, a type or a constant *)
  | Module
  | Functor
  | Module_type

type item = {
  name : string;  (** `type`, the name of a C function for example *)
  text : string;  (** what to write for it: `` `type` ``, as it is a keyword *)
  kind : kind;
}
(** A name that is offered. *)

type t = {
  replaces : Source.Span.t;
      (** the word that the cursor is in or at the end of, or the empty span at
          the cursor if there is none, also if a word starts there *)
  items : item list;  (** at least one, and not filtered by that word *)
}
(** What can be written at a cursor. A name that stands for two things, as a
    function and a module, is there twice. *)

val at : Workspace.t -> Path.t -> Source.Offset.t -> t option
(** [at workspace path offset] is what can be written at [offset] in the file at
    [path], if the token before that word is a `::` and the path up to there
    stands for a module.

    Where a path ends in an expression or a type, both the values and the types
    are offered: an unfinished line can be read as the other one. Elsewhere only
    what can be there is:

    {v
    after the `::` of                   offered
    ----------------------------------  ---------------------------------------
    an expression, or a type            functions, variables, types, constants
    module m = coll::                   functors
    module m : coll::                   module types
    using coll::                        all of them
    using module coll::, f(coll::),     nothing else
      struct c::, coll::|::Key
    v}

    A module is offered in each, as the path can go on from it.

    In an expression, something `static` of a C header is offered only if the
    code is in the C file that has that copy of it. With `static int counter;`
    in `h.h`, `counter` is not offered after `lib::h::`, where `lib.clm`
    includes the header, nor after `h::` in the body of a functor.

    It is [None] where nothing is offered: with no `::` before the word, in a
    comment or a string, after what is no module, as a functor, in code that the
    compiler does not look at yet, as `sizeof(shape::)`, and if the file could
    not be checked.

    It costs one check of the file, and for n names in the module O(n log n). *)
