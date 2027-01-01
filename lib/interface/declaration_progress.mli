(** How far the declarations of the functions and variables of a file are read.
    [Interface] reads one when it is needed, as it defines its types, since a
    constant in a type can call a function that is declared below it:

    {v
    int[inner::two()] cells;         needs the type of `inner::two`
    module inner {
        constexpr int two() { return 2; }
    }
    v}

    {v
    unread  ------->  being read  ------->  read
             first                 its type
             needed                is known
    v}

    All the declarations of a name are read together, in the order of the file,
    as each later one is compared with the first. So it does not matter for the
    errors whether something needs the name early:

    {v
    long size(int n);
    constexpr int size(int n) { return n; }    error: `size` redeclared with a
                                               different type
    v} *)

type t

type declaration
(** One declaration, as `int a, b;` or [int f(int n) { return n; }]. *)

val create : unit -> t

val wait : t -> Symbol.t list -> (unit -> unit) -> declaration
(** [wait t symbols read] is a declaration of [symbols], such as `a` and `b` for
    `int a, b;`, which [read ()] reads. Those of one symbol must wait in the
    order of the file. [symbols] is empty for a declaration of which [Modules]
    has reported the name. *)

val read : declaration -> unit
(** [read declaration] reads [declaration], after the earlier ones of its
    symbols. It does nothing if it was read, or is being read. *)

(** What {!read_all} finds of a symbol. *)
type found =
  | Read
  | Needs_itself
      (** One of its declarations is being read, which has asked for it:

          {v constexpr int size(int[size(1)]* p) { return 1; } v} *)

val read_all : t -> Symbol.t -> found
(** [read_all t symbol] reads every declaration of [symbol] that is not read
    yet. A symbol that the file does not declare as a function or a variable has
    none, and is [Read]. *)
