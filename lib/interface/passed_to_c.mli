(** Finds what C cannot pass among the types of the `extern` declarations of a
    file.

    {v
    type Empty = struct {};
    type Node = struct { void(int[4], int)* call; };

    extern int first(int[4] all);            C has no array by value
    extern int second(Empty empty);          and no value of size 0
    extern int third(lib::Buffer buffer);    nobody knows how to pass a type
                                             that `lib.clmi` hides
    extern void add(Node* node);             C can call `call`, which takes one
                                             of these
    v} *)

type use =
  | By_value  (** the type of a parameter or a result *)
  | Variable
      (** the type of a variable, which C shares and does not pass: only the
          function types in it are looked at *)

type t = {
  at : Source.Span.t;  (** where [ty] is written *)
  ty : Ty.t;
  use : use;
  incomplete : Ty.t -> (Source.Span.t -> Source.Diagnostic.t) option;
      (** the error for a type whose size has to be known, as
          [Elaborate.incomplete] gives it *)
  passed_by : string option;
      (** the note that says which declaration passes [ty] to C, if [at] is not
          in it *)
}
(** A type in an `extern` declaration, or one that such a declaration in the
    `.clmi` passes and the `.clm` defines. *)

val check :
  Ty.structs ->
  module_id:Symbol.Module_id.t ->
  t list ->
  Source.Diagnostic.t list
(** [check structs ~module_id declared] is what is wrong with [declared], all
    those of a file of the module [module_id], in the order they are written.
    [structs] has the members of every struct.

    {v
    error: C cannot take or return an array by value
     1 │  extern int first(int[4] all);
       │                   ^^^^^^ has type `int[4]`
       = note: C turns an array parameter into a pointer to its first element, but `int[4]` in Clam is the whole array, passed by value
       = help: use a pointer: `int[4]*`
    v}

    A function type is looked at wherever C can get to it: behind a pointer, in
    a member, or in another function type. The error is then at the declaration
    and names the member:

    {v
    error: C cannot take or return an array by value
     3 │  extern void add(Node* node);
       │                  ^^^^^ leads to the member `call` of `Node`, whose type is `void(int[4], int)*`
       = note: C turns an array parameter into a pointer to its first element, but `int[4]` in Clam is the whole array, passed by value
       = help: use a pointer: `void(int[4]*, int)*`
    v}

    If the struct is written in another file, or made by an application of a
    functor, the types have their modules, and there is no help, as this file
    cannot change the member:

    {v
    error: the size of `Hidden` is not known
     5 │  extern void keep(lib::Handle* handle);
       │                   ^^^^^^^^^^^^ leads to the member `use` of `lib::Handle`, whose type is `void(lib::Hidden)*`
       = note: only `lib.clm` knows its definition
    v}

    Each member is reported once, at the first of [declared] that leads to it,
    and each struct is looked at once for all of [declared]. The members of a C
    struct are left out, as a header has declared them. *)

val abstract_types : Ty.structs -> ('a * Ty.t) list -> 'a Symbol.Map.t
(** [abstract_types structs declared] is each abstract type that the function
    types in [declared] take or return by value, with the first declaration that
    does. For the type of `fill` it is `Buffer`, with what is given for `fill`:

    {v
    // lib.clmi
    type Buffer;
    extern void fill(Buffer buffer);
    v}

    Only `lib.clm` can tell whether C can pass a `Buffer`. *)
