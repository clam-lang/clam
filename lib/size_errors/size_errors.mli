(** The errors for a type that is too large, and for one of size 0 that is
    passed to C, wherever that is found.

    {v
    type Big = struct { char[1000000000] all; };
    type Many = struct { Big[2000000000] all; };
    v}

    {v
    error: type is too large
     2 │  type Many = struct { Big[2000000000] all; };
       │                           ^^^^^^^^^^ too many elements
    v}

    `Interface` and `Check` find one that is written, and one that a functor
    makes for its argument. A type that only the code of a functor has is found
    by the driver, when it makes the code of an application. *)

(** What makes a type of an application too large, if nothing in it is too large
    itself. *)
type reason =
  | Elements of Layout.t
      (** It is an array with too many elements of this size. *)
  | Members of Layout.t
      (** It is a struct, a union or an enum union, and this is the size of its
          largest member. *)

val too_many_elements : Source.Span.t -> Source.Diagnostic.t
(** [too_many_elements span] is the error for an array that is written with the
    length at [span], as above. *)

val largest_member : Layout.t -> Source.Span.t -> Source.Diagnostic.t
(** [largest_member member span] is the error for the body of a struct, a union
    or an enum union, at its largest member, which has the size of [member]:

    {v
     3 │  type Two = struct { Half a; Half b; };
       │                           ^ the largest member, of 576460752303423490 bytes
    v} *)

val made_by_application :
  ?only_in_code_of:string ->
  (Format.formatter -> 'ty -> unit) ->
  'ty ->
  reason ->
  Source.Span.t ->
  Source.Diagnostic.t
(** [made_by_application ?only_in_code_of pp ty reason span] is the error for
    [ty], which is too large because of what an application of a functor puts in
    it. [span] is the application, and [pp] writes the type:

    {v
    error: type is too large
     9 │  module large = many(bytes);
       │                 ^^^^^^^^^^^ makes `bytes::Key[2000000000]`, which has too many elements
       = note: an element has 1000000000 bytes
    v}

    [only_in_code_of] is the name of the functor, if its interface does not show
    the type. A note says that then. *)

type header_struct = {
  name : string option;  (** `struct most`, or [None] if it has no name *)
  header : string;  (** `<most.h>` *)
}
(** A struct or a union of a C header, as a message names it. *)

val used_by_file :
  ?in_struct:header_struct ->
  (Format.formatter -> 'ty -> unit) ->
  'ty ->
  Source.Diagnostic.t
(** [used_by_file ?in_struct pp ty] is the error for a type that is too large
    and that no file of Clam writes or makes, so that there is no place to show.
    A C header can have an array of 2^60 bytes, and C accepts that:

    {v struct most { char all[1152921504606846976]; }; v}

    {v
    error: this module uses a type that is too large
      = note: the type is `char[1152921504606846976]`
      = note: it is the type of a member of `struct most` in `<most.h>`
    v}

    [in_struct] is the struct with that member. It is left out if there is none,
    as for `extern char all[1152921504606846976];`, or if the member only points
    to the type. *)

(** {1 Size 0}

    Standard C has no type of size 0, and in C++ an empty struct has size 1. So
    a C++ function finds the arguments after one in other places than Clam puts
    them. *)

val zero_passed_to_c :
  (Format.formatter -> 'ty -> unit) ->
  'ty ->
  Source.Span.t ->
  Source.Diagnostic.t
(** [zero_passed_to_c pp ty span] is the error for a [ty] of size 0, written at
    [span], that a C function takes or returns by value:

    {v
    error: C cannot take or return a value of size 0
     2 │  extern int take(int before, Empty empty, int after);
       │                              ^^^^^ has size 0
       = note: standard C has no type of size 0, and an empty struct has size 1 in C++
       = help: use a pointer: `Empty*`
    v} *)

val zero_for_dots :
  (Format.formatter -> 'ty -> unit) ->
  'ty ->
  Source.Span.t ->
  Source.Diagnostic.t
(** [zero_for_dots pp ty span] is the error for the argument at [span] for the
    `...` of a function, whose type [ty] has size 0:

    {v
    error: cannot pass `Empty` to a variadic function
     6 │      stdio::printf(c"%d", empty, 1);
       │                           ^^^^^ has size 0
       = note: standard C has no type of size 0, and an empty struct has size 1 in C++
       = help: use a pointer: `Empty*`
    v} *)

val zero_for_dots_in_code_of :
  string ->
  (Format.formatter -> 'ty -> unit) ->
  'ty ->
  Source.Span.t ->
  Source.Diagnostic.t
(** [zero_for_dots_in_code_of functor_ pp ty span] is the error for such an
    argument in the code of [functor_], where the application at [span] makes
    [ty] a type of size 0:

    {v
    error: cannot pass `log::log(empty)::Entry` to a variadic function
     4 │  module a = log::log(empty);
       │             ^^^^^^^^^^^^^^^ makes `log::log(empty)::Entry`, which has size 0
       = note: the code of `log` passes one to a variadic function
       = note: standard C has no type of size 0, and an empty struct has size 1 in C++
    v} *)
