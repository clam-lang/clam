(** An instance of a module type: the same declarations, each with a symbol of
    its own.

    {v
    module type Ord { type Key; int compare(Key a, Key b); }
    module type Ints = Ord<Key = int>;

    Ord    Key#0  compare#1
    Ints   Key#3  compare#4      and 2 is the index of the instance
    v}

    The instance takes an index of the symbols, so that no two instances of a
    module are equal. `Key` is still abstract in what {!make} gives, and the
    caller completes it.

    {1 What is in the module type}

    A module that is only declared, as `module inner : T;`, has an instance of
    its own in each instance of what it is in. One that is bound with `=` is the
    same module in all of them, unless it is another name for one that is
    declared:

    {v
    module type Outer {              an instance x of Outer
        module inner : Inner;        x::inner   a new instance of Inner
        module shape = shape;        x::shape   shape
        module again = inner;        x::again   x::inner
    }
    v}

    In a parameter of a functor, `again` is a module of its own. It has the
    types of `inner`, and functions and variables of its own. That is so for
    every alias whose path starts at a module of the parameter:

    {v
    module type In {
        module shape = lib::shape;      in a parameter `b`: `lib::shape`
        module again = shape;           a module of its own
        module deep = shape::deep;      a module of its own
    }
    v}

    A module type that is made there can use the types beside it, so each
    instance has one of its own too:

    {v
    module type Outer {              an instance x of Outer
        type T;                      x::T
        module type In {             x::In, in which
            T* get();                  get returns an x::T*
        }
        module type Wrap {           x::Wrap, in which
            module type Again = In;    Again is x::In
        }
    }
    v}

    It is made once for each instance of the outermost module type, however many
    names it has and wherever they are. *)

type made = {
  instance : Module_contents.t;
  next_index : int;  (** the first that no symbol in [instance] has *)
}

val make :
  loaded:Module_contents.Loaded.t ->
  ?arguments:Module_contents.argument list ->
  Module_contents.t ->
  id:Symbol.Module_id.t ->
  owner:Symbol.Owner.t ->
  next_index:int ->
  made
(** [make ~loaded ?arguments base ~id ~owner ~next_index] is an instance of the
    module type [base], in the file of the module [id]. Its symbols belong to
    [owner], and are numbered from [next_index].

    [arguments] is for a [base] that can name the parameters of a functor. Where
    it has a module type of a parameter, the instance has that of the argument.
*)

val alias :
  loaded:Module_contents.Loaded.t ->
  Module_contents.alias ->
  id:Symbol.Module_id.t ->
  next_index:int ->
  made
(** [alias ~loaded of_ ~id ~next_index] is what an alias of the module in [of_]
    stands for in a module type. It has the same symbols, and
    {!Module_contents.aliased} gives that module. The other arguments are as for
    {!make}. *)

val of_parameter :
  loaded:Module_contents.Loaded.t ->
  Module_contents.t ->
  id:Symbol.Module_id.t ->
  owner:Symbol.Owner.t ->
  next_index:int ->
  made
(** [of_parameter ~loaded parameter ~id ~owner ~next_index] is the module that a
    second name for [parameter] stands for, in the body of a functor. The other
    arguments are as for {!make}.

    {v
    module type Any { type Key; int f(int n); }

    module keep(elem : Any) {       elem     Key#4  f#5
        module inner = elem;        inner    Key#4  f#5
    }
    module a = keep(shape);         a::inner has the Key and the f of shape
    v}

    It has the names of [parameter] with the same symbols, but it is another
    module. So an application replaces each symbol by the one of the argument,
    and does not put the whole argument here. *)

type applied = {
  result : Module_contents.t;
  applied_again : Module_contents.application list;
      (** what the functors of the arguments make in it, see
          {!Module_contents.application} *)
  shown_functors : Module_contents.shown_functor list;
  next_index : int;
}

val apply :
  loaded:Module_contents.Loaded.t ->
  Module_contents.t ->
  around:Module_contents.around option ->
  arguments:Module_contents.argument list ->
  application:Symbol.Application.t ->
  at:Source.Span.t ->
  id:Symbol.Module_id.t ->
  owner:Symbol.Owner.t ->
  next_index:int ->
  applied
(** [apply ~loaded contents ~around ~arguments ~application ~at ~id ~owner
     ~next_index] is the module that a functor makes at [at], whose body
    declares [contents]. [around] is for a functor in a module that another
    application made. It is in the file of the module [id], where its functions
    and variables belong to [owner] and are numbered from [next_index].

    {v
    module cell(elem : Ord) {         module a = cell(int_ord);
        type Cell = elem::Key*;         a::Cell    the type of cell(int_ord)
        int checks = 0;                 a::checks  a new variable
        module order = elem;            a::order   a new module with the names
                                                   of elem, from int_ord
        module own : Ord = elem;        a::own     a new module
        module same = own;              a::same    a::own
    }
    v} *)

(** {1 What a declared module is}

    An alias stands for what it names. When that becomes another module, as in
    an instance or in the `.clm` that defines it, the alias goes along. These
    keep what each module has become, by its instance, and each functor. *)

val nothing_becomes : unit -> Module_contents.becomes
(** [nothing_becomes ()] is that every module and functor is still what it was.
*)

val functor_became :
  Module_contents.becomes ->
  Module_contents.applicable ->
  Module_contents.applicable option
(** [functor_became becomes functor_] is what [functor_] is now, or [None] if it
    is still itself. *)

val add_becomes :
  loaded:Module_contents.Loaded.t ->
  Module_contents.paired ->
  Module_contents.becomes ->
  Module_contents.becomes
(** [add_becomes ~loaded pair becomes] says that the module [pair.declared] is
    [pair.other] now, and each functor that it declares is the one of that name
    there. The module itself stays what it is if it is a whole file. *)

val follow_alias :
  Module_contents.becomes ->
  Module_contents.module_ Module_contents.place Module_contents.entry ->
  Module_contents.module_ Module_contents.place Module_contents.entry
(** [follow_alias becomes entry] is what [entry] has become, or [entry] if it
    stayed the same. *)
