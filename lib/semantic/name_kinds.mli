(** What kind of thing each name of a file stands for, for an editor that
    colours a name by what it is, which its syntax does not say.

    In this file, `shape.clmi` has [type Point = struct { int x; int y; };] and
    `int sum(Point* p);`:

    {v
    module shape = #include "shape";

    constexpr int LIMIT = 3;

    int area(shape::Point* p) {
        auto copy = *p;
        return shape::sum(p) + copy.x + LIMIT;
    }
    v}

    Its names are these:

    {v
    the name     its kind    its site
    -----------  ----------  -------------
    shape        Module      Uses_here
    LIMIT        Constant    Declares_here
    area         Function    Declares_here
    shape        Module      Uses_here
    Point        Type        Uses_here
    p            Parameter   Declares_here
    copy         Variable    Declares_here
    p            Parameter   Uses_here
    shape        Module      Uses_here
    sum          Function    Uses_here
    p            Parameter   Uses_here
    copy         Variable    Uses_here
    x            Member      Uses_here
    LIMIT        Constant    Uses_here
    v}

    Keywords, literals and comments are not here, as the syntax says what they
    are. *)

type kind =
  | Module
  | Functor
  | Module_type
  | Type
  | Function
  | Parameter  (** of a function. A parameter of a functor is a [Module]. *)
  | Variable
      (** also a macro of a C header that is not a constant, as `errno` *)
  | Constant
      (** a `constexpr` constant, a macro of a C header with a value, or an
          enumerator of a C header *)
  | Enumerator  (** `RED` in [enum { RED, GREEN }] of Clam *)
  | Member  (** a member of a struct or a union, or a case of an `enum union` *)

(** What else is known of a thing, whatever its kind. *)
type modifier =
  | Readonly
      (** a [Constant], an [Enumerator], or a variable, a parameter or a member
          whose own place is `const`: `p` in `int* const p`, and not in `const
          int* p` *)
  | Abstract
      (** a type whose definition is not known here: `Key` in `type Key;`, and
          `elem::Key` with [elem : Ord] *)
  | In_system_header
      (** a function, a variable, a type or a macro that a header such as
          `<stdio.h>` declares ({!Workspace.is_system_header}) *)

type t = {
  span : Source.Span.t;  (** the name *)
  kind : kind;
  modifiers : modifier list;  (** each once *)
  site : Named.site;
      (** whether the name declares what it stands for. An alias, as `b` in
          `module b = a;`, uses the module of `a`. *)
}

val in_file : Workspace.t -> Path.t -> t list
(** [in_file workspace path] is each name in the file at [path] whose kind is
    known, in the order of the text. No two have the same span. It is empty if
    the file could not be checked.

    These names are left out:

    - one that stands for nothing, as `missing` in `return missing;` where
      nothing declares `missing`
    - a parameter of a function without a body, as `p` in `int sum(Point* p);`,
      as nothing can use it and no phase notes it
    - one of a constant whose initializer has an error, as the check gives it no
      value
    - one of a `using` that brings in things of different kinds or modifiers:
      `inner` in `using lib::inner;`, where `lib` has [int inner = 3;] and
      [module inner { int depth = 1; }] *)
