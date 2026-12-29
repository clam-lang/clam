(** Finds the instances of module types in a file: the modules that are given a
    module type, and the parameters of functors. Their names and types have
    symbols of their own, which no declaration has, so the language server goes
    back from them to what is written:

    {v
    module type Ord {
        type Key;                      2
    }
    module s : Ord = int_ord;          4
    int f(s::Key* k) { return 0; }
    v}

    For the cursor on `s::Key`, `s` is declared on line 4, and its `Key` on line
    2. *)

type t = {
  name : Token.t option;
      (** of the module or the parameter, and [None] for `S<N = T>`, which makes
          a module type *)
  made : Modules.instantiated;
}

val in_file : Driver.file -> t list
(** [in_file file] is each instance that [file] makes, in the order written:
    `module s : S = a;`, `module s : S;`, `S<N = T>` and `elem : S` of a
    functor, also inside a module type or a functor. *)

val declared_as : t list -> Symbol.t -> Symbol.t
(** [declared_as instances symbol] is what a module type declares, of which
    [symbol] is the copy in one of [instances]: the `Key` of `Ord` for `s::Key`.
    It goes through an instance of an instance, as for `module s : Ord<Key =
    int> = a;`. It is [symbol] itself if that is no such copy, or is one of a
    module inside an instance. *)

val name_of : t list -> Modules.t -> Token.t option
(** [name_of instances m] is the name that [m] is declared with, if [m] is one
    of [instances] and has one. *)
