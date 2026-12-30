(** What a name is declared in, or a struct or enum is written in, inside the
    file that it is from. A {!Module_id} says which file that is.

    {v
    // main.clm
    module shape = #include "shape";     owner of what is declared
    int limit = 3;                       limit                      In_file []
    module type Ord {
        type Key;                        Key                        Module_type
        int compare(Key* a, Key* b);     compare                    Module_type
    }
    module type Ints = Ord<Key = int>;   the compare of Ints        Module_type
    module s : Ord = shape;              the Key and compare of s   Module ["s"]
    module cell(elem : Ord) {            the Key of elem            Parameter, ["elem"] of `cell`
        type Cell = struct {             Cell                       Functor, `cell`
            elem::Key key;
        };
    }
    module counter {
        int value;                   value                      In_file ["counter"]
    }
    v}

    What depends on it:

    - What a module type or a functor declares is in no program by itself. So
      [Lower] leaves the bodies of its structs out of Core.
    - What a module with a module type has can be C's, though its module type
      does not say so. So [Lower] has every function and variable of a [Module]
      as one of Clam's, and [Mono] finds out what it is.
    - What is said of a type whose size is not known. For `Key` in `Ord` it is
      "the module type does not say what it is", and for `Stack` of `stack.clmi`
      "only `stack.clm` knows its definition". The `Key` of a parameter has a
      size, though it is not known yet which.

    It does not say which definition something is: {!Symbol.equal} and
    {!Body_id.equal} do not look at it, but for an [Application]. *)

type declared =
  | By_body
      (** what stands in the braces of the functor, or of a module in them *)
  | By_module_type
      (** what a module in the body has by its module type. It stands for
          something of the module that it is made from, as for a [Module]. *)

type t =
  | In_file of string list
      (** the file itself, or a module that is written in it with a body, by its
          path from there: [[]] for what is at the top level, and
          [[ "counter" ]] for what `module counter` has in its body. What is
          declared in a function has the owner [[]]. *)
  | Module of string list
      (** a module in the file that has a module type, by its path from there:
          [[ "s" ]]. A symbol of it stands for one of the module that it is made
          from, which [Mono] puts in its place. *)
  | Module_type
      (** a module type, or an instance of one, as `Ord` and `Ints` *)
  | Parameter of { of_functor : string list; path : string list }
      (** a parameter of a functor, with its name in [path]: [[ "elem" ]]. A
          module in it has a longer path, as [[ "elem"; "inner" ]] for
          `elem::inner`. [of_functor] is the path of the functor, as
          [[ "cell" ]], for a message about two parameters of one name. *)
  | Functor of {
      functor_ : Application.functor_;
      path : string list;
      declared : declared;
    }
      (** the body of [functor_]. [path] is as for a [Module], and is [[]] for
          what is in no module of the body:

          {v
          module cell(elem : Ord) {
              int checks = 0;            []           By_body
              module own {
                  int count = 0;         ["own"]      By_body
              }
              module s : Ord = elem;     ["s"]        By_module_type
          }
          v} *)
  | Application of {
      application : Application.t;
      path : string list;
      declared : declared;
    }
      (** what a type or an enumerator in the body of a functor is once that is
          applied, as the `Cell` of `module a = cell(int_ord);`. It belongs to
          the module that has the functor. The rest is as for a [Functor]. *)

val path : t -> string list
(** [path t] is the path from the file to [t], or [[]] for what is at the top
    level of the file and for a module type. In a message that has to tell two
    types with one name apart, it comes after the name of the file:
    `main::s::Point`. For an application it is the application itself, as in
    `coll::cell(int_ord)::Cell`. *)

val segments : t -> Application.segment list
(** [segments t] is {!path} before it is text, for a message that chooses how it
    names the files of the arguments. *)

val inside : t -> string -> t
(** [inside t name] is the owner of what is in the module [name], where [t] is
    the owner of that module: [Module [ "s"; "inner" ]] for `inner` in
    [Module [ "s" ]]. In a module type it is [Module_type]. *)

val with_body : t -> string -> t
(** [with_body t name] is the owner of what `module name` declares in its body,
    where [t] is the owner of that module: [In_file [ "outer"; "counter" ]] for
    a `counter` in [In_file [ "outer" ]]. It raises if [t] is neither an
    [In_file] nor a [Functor], as no other can have a module with a body.

    See {!seen_from_outside} for what the users of `module name : S` see. *)

val seen_from_outside : t -> t
(** [seen_from_outside t] is the owner of what a module type shows of a body
    whose own names have the owner [t]:

    {v
    module counter : { void add(); } {      the add of users    Module ["counter"]
        int count = 0;                      count and this add  In_file ["counter"]
        void add() { count++; }
    }
    v}

    For a module in the body of a functor it is the [Functor] with
    [By_module_type], and for the functor itself it is [t]. It raises if [t] is
    of no body in braces. *)

val parameters_of : Application.functor_ -> t
(** [parameters_of functor_] is the owner of the parameters of [functor_], and
    [inside (parameters_of functor_) "elem"] that of what is in one of them. *)

val in_application : t -> made:t -> t
(** [in_application t ~made] is the owner of the functions and variables that
    [t], a [Functor], has in it, in an application that makes the module [made].
    With [Module [ "a" ]] for [made], and the path [[ "keys" ]] in [t], it is
    [Module [ "a"; "keys" ]]. It raises if [t] is not a [Functor]. *)

val application : t -> Application.t option
(** [application t] is the application of an [Application], and [None] for any
    other. *)

val apply : t -> Application.t -> t
(** [apply t application] is the owner of what [t], a [Functor], has in it, once
    that is applied. If [application] is of a functor inside that one, it is the
    application around it:

    {v
    module outer(elem : Ord) {
        type Id = enum { None };                     Functor, `outer`
        module inner(other : Ord) { ... }
    }
    v}

    With `outer(int_ord)::inner(long_ord)`, the owner of what `Id` has in it is
    `outer(int_ord)`. If [application] is of another functor, the owner stays
    [t], as for the names of `outer` when its own body applies `inner`.

    For an [Application] it replaces the arguments. It raises for any other. *)

val unapply : t -> (Application.t * t) option
(** [unapply t] is the application of an [Application], with the [Functor] that
    [apply] was given, and [None] for any other. *)
