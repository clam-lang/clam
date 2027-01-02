(** Finds the modules that a file makes: those that are given a module type, the
    parameters of functors, and what functors make. Their names and types have
    symbols of their own, which no declaration has, so a search goes back from
    them to what is written:

    {v
    module type Ord {
        type Key;                      2
    }
    module s : Ord = int_ord;          4
    int f(s::Key* k) { return 0; }
    v}

    For `s::Key`, `s` is declared on line 4, and its `Key` on line 2. The place
    of `s` is in the table of the file ([Named.places]); this module knows the
    way from `s::Key` to the `Key` of `Ord`. *)

type origin =
  | From of Modules.t
      (** an instance of this one: a module type, or what the body of a functor
          has *)
  | Second_name_of_argument of Modules.t
      (** `a::copy`, for the `copy` in the body of the functor:

          {v
          module apply(elem : Any) { module copy = elem; }
          module a = apply(keys);
          v}

          `a::copy` is a module of its own, but what is in it are the names of
          `keys`. So only the module leads to the body, and its `Key` does not.
      *)

(** Whether a declaration gives the module its name. *)
type naming =
  | Named
      (** `s` of `module s : Ord = int_ord;`, `b` of `module b =
          cell(int_ord);`, and the parameter `elem` of
          [module cell(elem : Ord) { }]: the name is where the module is
          declared *)
  | Nameless
      (** `s::inner`, if `Ord` has a module `inner`, the module that a body with
          a module type starts from, and what `S<N = T>` makes: each has the
          place of what it is made from *)

type binding = {
  parameter : Modules.t;
  given : Modules.t;
  loaded : Modules.Loaded.t;  (** the files that these two reach *)
}
(** What a parameter of a functor stands for: `elem` and `int_ord` for
    `cell(int_ord)`. A search goes from one check to another, each of which has
    files of its own, so a binding has those of the check that it is from. *)

type t = {
  naming : naming;
  module_ : Modules.t;
  origin : origin;
  code : Modules.t option;
      (** what defines the names that a module type declares: `int_ord` for
          `module s : Ord = int_ord;`, and for a body in braces the names in
          there, both for the instance that users see and for the one that the
          body starts from. It is [None] if that is not in this file. *)
  functors : Modules.paired_functor list;
      (** each functor of the module type, with the one of the instance *)
  bindings : binding list;
      (** the parameters of the functor that makes it, and of the functors
          around that one. It is empty for a module that no functor makes. *)
  alias_target : Modules.t option;
      (** For a module that the module type declares as another name, the module
          of the same instance that it is another name for: `e::order` for
          `e::again`, with [module type Holds { module again = order; }] and
          [module cell(e : Holds) { }]. The instance makes a module of its own
          for each name. *)
}

type 'a step = {
  found : 'a;
  bindings : binding list;
      (** for a step into a functor, what its parameters stand for there *)
  bindings_around : binding list;
      (** For a step into a functor that an application makes, what that one
          gives. If `elem` is `a`, and `a::make` is a functor in the body of
          `outer`, the step from `elem::make` to it is one into `outer` too,
          with the arguments in `module a = outer(int_ord);`. *)
}
(** One step closer to the code that defines something. In

    {v
    module cell(elem : Ord) : CellOf { module order = elem; }
    module b = cell(int_ord);
    v}

    the step from `b::order` leads to the `order` of `cell`, where `elem` is
    `int_ord`. *)

type index
(** The modules of {!t} that some files make, with what each step of a search
    can lead to, found once for all searches. *)

val in_files : loaded:Modules.Loaded.t -> Driver.file list -> index
(** [in_files ~loaded files] is each of these modules that [files] make: `module
    s : S = a;`, `module s : S;`, `S<N = T>`, `elem : S` of a functor, `module
    inner = elem;` in one, and `module a = cell(s);`, also inside a module type
    or a functor. What a functor of another file makes is found only if that
    file is there too.

    The functions below look up what they need in maps, which are made the first
    time one of them needs each. So a search costs as much as its steps, and not
    as much as all the modules of the program. *)

val declared_as : index -> Symbol.t -> Symbol.t
(** [declared_as index symbol] is what a module type declares, of which [symbol]
    is the copy in one of the modules of [index]: the `Key` of `Ord` for
    `s::Key`. It goes through an instance of an instance, as for `module s :
    Ord<Key = int> = a;`. It is [symbol] itself if that is no such copy. *)

val functor_declared_as :
  index -> Symbol.Application.functor_ -> Symbol.Application.functor_
(** [functor_declared_as index functor_] is the functor of a module type that
    [functor_] is the copy of in one of the modules of [index]: the `sorted` of
    `Collections` for `c::sorted`, after `module c : Collections = coll;`. It is
    [functor_] itself if that is no such copy. *)

val made_from : index -> Symbol.t -> Symbol.t step option
(** [made_from index symbol] is one step from [symbol] to where it is defined.
    That is what the code of one of the modules of [index] has for it, or else
    what the module type or the functor declares that the instance is made from:

    {v
    module cell(elem : Ord) : CellOf {
        type Cell = elem::Key*;            3. the `Cell` in the body
    }                                      2. the `Cell` of `CellOf` for `cell`
    module b = cell(int_ord);              1. `b::Cell`
    v}

    It is [None] if [symbol] is not of an instance. *)

val module_made_from : index -> Modules.t -> Modules.t step option
(** [module_made_from index m] is one step from the module [m] to where it is
    defined: `int_ord` for the `s` of `module s : Ord = int_ord;`. A module in
    another goes to the one that the code has there, as in {!made_from}. *)

val functor_copied_from :
  index ->
  Symbol.Application.functor_ ->
  Symbol.Application.functor_ step option
(** [functor_copied_from index functor_] is one step of {!functor_declared_as},
    or [None] if [functor_] is no copy. *)

val functor_in_body :
  index ->
  Symbol.Application.functor_ ->
  Symbol.Application.functor_ step option
(** [functor_in_body index functor_] is, for a functor in a module that an
    application makes, the same one in the body of the functor that is applied:

    {v
    module outer(elem : Ord) { module inner(other : Ord) { ... } }
    module a = outer(int_ord);
    v}

    The two are one declaration, so `a::inner` has the place of `inner`. But
    only the step from `a::inner` says that `elem` is `int_ord` there. It is
    [None] for any other functor. *)

val functor_in_code :
  index ->
  Symbol.Application.functor_ ->
  Symbol.Application.functor_ step option
(** [functor_in_code index functor_] is what the code of one of the modules of
    [index] has for a functor of its module type: the `sorted` of `coll` for
    `c::sorted`, after `module c : Collections = coll;`. It is [None] if none of
    them has [functor_], or has no code in its file. *)

val base_of_nameless : index -> Modules.t -> Modules.t option
(** [base_of_nameless index m] is what [m] is made from, if [m] is one of the
    modules of [index] and [Nameless]: a module inside another, whose name is
    declared in the module type, or in the body of the functor that makes it. It
    is [None] for a module that has a name of its own, which is where that is
    declared:

    {v
    // coll.clm
    module cell(elem : Ord) {
        module own : Ord = elem;           `own`, the base of `b::own`
    }
    // main.clm
    module b = coll::cell(int_ord);        `b`, which is Named
    v} *)

val module_type_in_base : index -> Modules.t -> Modules.t option
(** [module_type_in_base index declares] is the module type of what an instance
    is made from that has the name of [declares] in the instance, if that is
    another: the `Step` of `Counter` for that of `one`, after
    [module one : Counter { ... }]. A module type with two names in the
    instance, as `In` and `Alias` after `module type Alias = In;`, gives the
    same answer for both. *)

(** {1 Another name in a module type}

    An instance makes a module of its own for each name that its module type
    declares, also for one that is another name for a module there:

    {v
    module type Holds {
        module order : Any;
        module again = order;              another name for `order`
    }
    module cell(e : Holds) {
        int twice(e::order::Key key) { return e::again::rank(key); }
    }
    v}

    `e::again` and `e::order` are two modules to the checker, but the names of
    both stand for the `order` of `e`. The functions below give, for what is in
    the module of such a name, what is in the module that it is another name
    for. *)

val module_in_alias_target : index -> Modules.t -> Modules.t option
(** [module_in_alias_target index module_] is `e::order` for the `e::again`
    above, and for a module inside `e::again` the one of its name inside
    `e::order`. It is [None] for any other module. *)

val symbol_in_alias_target : index -> Symbol.t -> Symbol.t option
(** [symbol_in_alias_target index symbol] is the `rank` of `e::order` for the
    `rank` of `e::again` above. It is [None] for a symbol of any other module.
*)

val functor_in_alias_target :
  index -> Symbol.Application.functor_ -> Symbol.Application.functor_ option
(** [functor_in_alias_target index functor_] is the functor of `e::order` for
    one of the same name in `e::again`. It is [None] for any other functor. *)

type beside
(** What a [.clm] defines the modules and functors of its interface as. *)

val beside_interface : loaded:Modules.Loaded.t -> Driver.file -> beside
(** [beside_interface ~loaded file] is what [file], a [.clm], defines what its
    interface declares by a module type as, and each functor of the interface
    that [file] defines as another. It is found the first time one of the
    functions below asks. *)

val definition_of : beside -> Symbol.t -> Symbol.t step option
(** [definition_of beside symbol] is what the [.clm] of [beside] defines
    [symbol] as, for a [symbol] of a module that its interface declares by a
    module type:

    {v
    // lib.clmi
    module counter : { int add(int n); };      `add`, for a user of `lib`
    // lib.clm
    module counter {
        int add(int n) { return n + 1; }       `add`, the function
    }
    v}

    What a functor of the `.clmi` makes goes to what the functor in the [.clm]
    makes. It is [None] for any other symbol, and for what the [.clm] does not
    define. *)

val module_definition_of : beside -> Modules.t -> Modules.t step option
(** [module_definition_of beside module_] is the module that the [.clm] of
    [beside] defines [module_] as, for one that its interface declares by a
    module type, or one inside that: the `counter` of `lib.clm` above for that
    of `lib.clmi`. *)

val functor_definition_of :
  beside ->
  Symbol.Application.functor_ ->
  Symbol.Application.functor_ step option
(** [functor_definition_of beside functor_] is the functor that the [.clm] of
    [beside] defines [functor_] as, for one in a module that its interface
    declares by a module type: the `sorted` in the braces for `lib::c::sorted`,
    with `module c : Collections;` in `lib.clmi` and
    [module c { module sorted(e : Ord) { ... } }] in `lib.clm`. A functor that
    the `.clmi` declares itself and the [.clm] defines as another goes to that
    one: `cell` for `again`, after `module again = cell;` in `lib.clm`. It is
    [None] for one that the [.clm] writes with a body, which is the same functor
    as in the `.clmi`. *)

(** {1 What is given for a parameter}

    These pair the parameter with what is given at each call, which costs as
    much as the module type of the parameter. *)

val given_for : binding -> Symbol.t -> Symbol.t step option
(** [given_for binding symbol] is what the module that is given has for a
    [symbol] of the parameter:

    {v
    module apply(m : Maker, e : Any) { module made = m::make(e); }
    module a = apply(tools, keys);
    v}

    For `m` with `tools` it is the `limit` of `tools` for `m::limit`, and what
    `tools::make` makes for what `m::make` makes. It is [None] if [symbol] is
    not of that parameter. *)

val module_given_for : binding -> Modules.t -> Modules.t step option
(** [module_given_for binding module_] is `tools` above for `m`, and for a
    module inside `m` the one that `tools` has. *)

val functor_given_for :
  binding ->
  Symbol.Application.functor_ ->
  Symbol.Application.functor_ step option
(** [functor_given_for binding functor_] is `tools::make` above for `m::make`.
*)

(** {1 What a rename follows} *)

val matched_by_name :
  loaded:Modules.Loaded.t -> Driver.file -> Modules.paired list
(** [matched_by_name ~loaded file] is each two modules that [file] matches by
    the names in them, so that a name of one and the same name of the other are
    renamed together:

    {v
    module type Ord {
        type Key;
        int compare(Key a, Key b);         Ord         with s, and with elem
    }
    module ints {
        type Key = int;
        int compare(int a, int b) { ... }
    }
    module s : Ord = ints;                 s           with ints
    module sorted(elem : Ord) { }
    module a = sorted(ints);               elem        with ints
    v}

    These are a module type or a module with each instance of it, an instance
    with its code, a module that an instance has as another name with the one
    that it names, a parameter with each argument, a module of the interface
    with what the [.clm] defines it as, and each of these pairs of the modules
    and the functors in them. Then come the module types that they declare,
    paired as [Modules.pair_module_types] pairs them. The names of the pairs
    themselves are not matched: `s` is not `Ord`, and the parameter `elem` of
    two functors is matched by its place and not by its name. *)
