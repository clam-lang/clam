(** The phase between [Lower] and the backend. It puts what a module is made
    from in the place of what its module type calls it.

    {v
    Lower        Core, in which s has a Point and a sum of its own
      |
      |  Core, and Lower.realized: what each of them really is
      v
    Mono         Core, in which there are only those of shape
      |
      v
    C_backend
    v}

    {1 Two names for one function}

    This is a program of two modules:

    {v
    // shape.clm
    type Point = struct { int x; int y; };
    int sum(Point* p) {
        return p.x + p.y;
    }

    // main.clm
    module shape = #include "shape";
    module type Shape {
        type Point = struct { int x; int y; };
        int sum(Point* p);
    }
    module s : Shape = shape;

    int main() {
        s::Point own = { 3, 4 };
        shape::Point other = { 5, 6 };
        return s::sum(&own) - shape::sum(&other);
    }
    v}

    For every phase before this one, `s` has a `Point` and a `sum` of its own.
    `s::Point` and `shape::Point` are two types, so `shape::sum(&own)` is an
    error. But only `shape` has code, and this is what the Core has to end up
    with. {!run} gets

    {v
    type s::Point@13 = struct { int; int; };
    type shape::Point@13 = struct { int; int; };

    import int s::sum#1(s::Point@13* );
    import int shape::sum#1(shape::Point@13* );

    int main() {
      s::Point@13 own;
      own = (s::Point@13){3, 4};
      shape::Point@13 other;
      other = (shape::Point@13){5, 6};
      s::Point@13* %2 = &own;
      int %3 = s::sum#1(%2);
      shape::Point@13* %4 = &other;
      int %5 = shape::sum#1(%4);
      int %6 = %3 - %5;
      return %6;
    }
    v}

    and gives

    {v
    type Point = struct { int; int; };

    import int sum(Point* );

    int main() {
      Point own;
      own = (Point){3, 4};
      Point other;
      other = (Point){5, 6};
      Point* %2 = &own;
      int %3 = sum(%2);
      Point* %4 = &other;
      int %5 = sum(%4);
      int %6 = %3 - %5;
      return %6;
    }
    v}

    One struct and one import are left, both of `shape`. Nothing is called
    through anything else, so a module type costs nothing when the program runs.
    The numbers after the names are gone because each name now stands for only
    one thing.

    {1 What is there so far}

    `module s : Shape = shape;` is still reported as not implemented. So
    {!realized} is empty for every program, and {!run} changes nothing yet. The
    Core above was made by giving {!run} a table that was written by hand, for a
    program in which `s` is a file with the contents of `Shape`. It is as
    [Core_text] prints it, except that a comment in OCaml needs the space in
    [* )].

    Making code for each use of a functor or a generic function will be the work
    of this phase too. *)

type realized = {
  type_of : Core.ty Symbol.Map.t;
      (** For an abstract type. If a module type has only `type Item;` and the
          module has `type Item = int;`, it is [int] here. *)
  body_of : Symbol.Body_id.t Symbol.Body_id.Map.t;
      (** for a struct, a union or an enum union: that of `shape::Point` for
          that of `s::Point` *)
  global_of : real_global Symbol.Map.t;
      (** for a function or a variable: `shape::sum` for `s::sum` *)
}
(** What each thing that a module type gives a module is in the module that it
    is made from. What is not in it stands for itself.

    Each of the three has only the next step, as in this program, where `shape`,
    `Shape` and `main` are as above:

    {v
    module s : Shape = shape;
    module t : Shape = s;

    t::sum   ---->   s::sum   ---->   shape::sum   ---->   not in global_of
    t::Point ---->   s::Point ---->   shape::Point ---->   not in body_of
    v}

    {!run} follows a name to the end. So the table must not lead back to where
    it started. *)

(** What a function or a variable stands for. *)
and real_global =
  | Clam_symbol of Symbol.t
      (** One that is written in Clam: for `s::sum` it is `shape::sum`. It can
          be of a module like `s` too, and then stands for another one. *)
  | C_global of { global : Core.global; header : C_include.entity option }
      (** One of C's, where the way ends. Say `s` is made from a module of
          `<stdio.h>`, and its module type has `puts`. Then `s::puts` is the
          `puts` of C, and [header] is what the generated C has to include for
          it. [header] is [None] for a function that Clam declares with
          `extern`. *)

val run : realized -> Core.t -> Core.t
(** [run realized core] is the module [core] with what each thing in [realized]
    stands for in its place, wherever one is used: in types, in calls and in
    what variables start as.

    - A struct that stands for another one is left out of the [adts].
    - An import becomes one of what is really used. It is there once, also if
      several modules are made from the same one.
    - A function of a C header has no import, so its header is added:

    {v
    import int puts(const char* );

    int main() {                          int main() {
      int %0 = puts(c"hi");                 int %0 = header::puts(c"hi");
      return %0;                            return %0;
    }                                     }
    v}

    Variables and functions that the module defines keep their names. *)
