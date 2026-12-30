(** Finds the modules that a file makes: those that are written in it with a
    body, those that are given a module type, the parameters of functors, and
    what functors make. Their names and types have symbols of their own, which
    no declaration has, so the language server goes back from them to what is
    written:

    {v
    module type Ord {
        type Key;                      2
    }
    module s : Ord = int_ord;          4
    int f(s::Key* k) { return 0; }
    v}

    For the cursor on `s::Key`, `s` is declared on line 4, and its `Key` on line
    2. *)

type origin =
  | From of Modules.t
      (** an instance of this one: a module type, or what the body of a functor
          has *)
  | In_braces  (** [module counter { ... }], whose names are declared there *)

type t = {
  file : Driver.file;  (** where it is written *)
  name : Token.t option;
      (** of the module or the parameter, and [None] for `S<N = T>`, which makes
          a module type, and for a module inside an instance *)
  module_ : Modules.t;
  origin : origin;
  functors : Modules.paired_functor list;
      (** each functor of the module type, with the one of the instance *)
}

val in_files : Driver.file list -> t list
(** [in_files files] is each of these modules that [files] make: `module s : S =
    a;`, `module s : S;`, `S<N = T>`, `elem : S` of a functor, `module inner =
    elem;` in one, and `module a = cell(s);`, also inside a module type or a
    functor. What a functor of another file makes is found only if that file is
    there too. *)

val declared_as : t list -> Symbol.t -> Symbol.t
(** [declared_as instances symbol] is what a module type declares, of which
    [symbol] is the copy in one of [instances]: the `Key` of `Ord` for `s::Key`.
    It goes through an instance of an instance, as for `module s : Ord<Key =
    int> = a;`. It is [symbol] itself if that is no such copy. *)

val functor_declared_as :
  t list -> Symbol.Application.functor_ -> Symbol.Application.functor_
(** [functor_declared_as instances functor_] is the functor of a module type
    that [functor_] is the copy of in one of [instances]: the `sorted` of
    `Collections` for `c::sorted`, after `module c : Collections = coll;`. It is
    [functor_] itself if that is no such copy. *)

val place_of : t list -> Modules.t -> (Driver.file * Token.t) option
(** [place_of instances m] is where the name of [m] is declared, if [m] is one
    of [instances]. For a module inside another, it is in the module type, or in
    the body of the functor that makes it:

    {v
    // coll.clm
    module cell(elem : Ord) {
        module own : Ord = elem;           `own`, for `b::own`
    }
    // main.clm
    module b = coll::cell(int_ord);        `b`
    v} *)
