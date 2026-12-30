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
  code : Modules.t option;
      (** what defines the names that a module type declares: `int_ord` for
          `module s : Ord = int_ord;`, and for a body in braces the names in
          there. It is [None] if that is not in this file. *)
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

val made_from : t list -> Symbol.t -> Symbol.t option
(** [made_from instances symbol] is one step from [symbol] to where it is
    defined. That is what the code of one of [instances] has for it, or else
    what the module type or the functor declares that the instance is made from:

    {v
    module cell(elem : Ord) : CellOf {
        type Cell = elem::Key*;            3. the `Cell` in the body
    }                                      2. the `Cell` of `CellOf` for `cell`
    module b = cell(int_ord);              1. `b::Cell`
    v}

    It is [None] if [symbol] is not of an instance. *)

val module_made_from : t list -> Modules.t -> Modules.t option
(** [module_made_from instances m] is one step from the module [m] to where it
    is defined: `int_ord` for the `s` of `module s : Ord = int_ord;`. A module
    in another goes to the one that the code has there, as in {!made_from}. *)

val functor_copied_from :
  t list -> Symbol.Application.functor_ -> Symbol.Application.functor_ option
(** [functor_copied_from instances functor_] is one step of
    {!functor_declared_as}, or [None] if [functor_] is no copy. *)

val functor_in_code :
  t list -> Symbol.Application.functor_ -> Symbol.Application.functor_ option
(** [functor_in_code instances functor_] is what the code of one of [instances]
    has for a functor of its module type: the `sorted` of `coll` for
    `c::sorted`, after `module c : Collections = coll;`. It is [None] if none of
    them has [functor_], or has no code in its file. *)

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

val definition_of : Driver.file -> Symbol.t -> Symbol.t option
(** [definition_of file symbol] is what [file] defines [symbol] as, for a
    [symbol] of a module that its interface declares by a module type:

    {v
    // lib.clmi
    module counter : { int add(int n); };      `add`, for a user of `lib`
    // lib.clm
    module counter {
        int add(int n) { return n + 1; }       `add`, the function
    }
    v}

    What a functor of the `.clmi` makes goes to what the functor in [file]
    makes. It is [None] for any other symbol, and for what [file] does not
    define. *)

val module_definition_of : Driver.file -> Modules.t -> Modules.t option
(** [module_definition_of file module_] is the module that [file] defines
    [module_] as, for one that its interface declares by a module type, or one
    inside that: the `counter` of `lib.clm` above for that of `lib.clmi`. *)

val functor_definition_of :
  Driver.file ->
  Symbol.Application.functor_ ->
  Symbol.Application.functor_ option
(** [functor_definition_of file functor_] is the functor that [file] defines
    [functor_] as, for one in a module that its interface declares by a module
    type: the `sorted` in the braces for `lib::c::sorted`, with `module c :
    Collections;` in `lib.clmi` and
    [module c { module sorted(e : Ord) { ... } }] in `lib.clm`. It is [None] for
    a functor that the `.clmi` declares itself, which is the same one in [file].
*)
