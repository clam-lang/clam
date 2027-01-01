(** A functor with its arguments. It says which type a `type` in the body of the
    functor is, once the functor is applied:

    {v
    // coll.clm
    module cell(elem : Ord) {
        type Cell = struct { elem::Key key; };
        int checks = 0;
    }

    // main.clm
    module a = coll::cell(int_ord);
    module b = coll::cell(int_ord);
    module c = coll::cell(long_ord);
    v}

    {v
                functor         arguments
    a::Cell     coll::cell      int_ord
    b::Cell     coll::cell      int_ord       the same type as a::Cell
    c::Cell     coll::cell      long_ord      another one
    v}

    The file that has the application is no part of it. So another module that
    applies `cell` to `int_ord` has the same `Cell`.

    The variables and the functions are not shared: `a::checks` and `b::checks`
    are two. So they have symbols of the module that `a` is in, as anything that
    is declared there. *)

(** Where a functor of a module is declared. *)
type functor_place =
  | Written_at of { origin : Origin.t; start : Source.Offset.t }
      (** By a declaration of its own, at the offset [start] of the file
          [origin]. For one that the `.clmi` declares, that is the `.clmi`, also
          where the `.clm` defines it. *)
  | Declared_in_instance of { index : int }
      (** By the module type of a module. With

          {v
          module type Collections {
              module sorted(elem : Ord) : SetOf<Key = elem::Key>;
          }
          module c : Collections = coll;
          module d : Collections = coll;
          v}

          `c::sorted` and `d::sorted` are two functors. The [index] is a number
          that no other functor and no symbol of the module has. *)
  | Declared_in_parameter of { index : int }
      (** By the module type of a functor's parameter, as `c::sorted` in the
          body of

          {v
          module use(c : Collections) { module ints = c::sorted(int_ord); }
          v}

          Which functor it is, is only known where `use` is applied. *)

type functor_ = {
  module_id : Module_id.t;
  place : functor_place;
  name : string;
  in_modules : string list;
      (** the modules around it, up to the file or the functor of [written_in],
          the outermost first. It is [[ "small" ]] for the `cell` in
          [module small { module cell(elem : Any) { ... } }], and [[ "c" ]] for
          the `sorted` of `module c : Collections = coll;`. *)
  written_in : written_in;
}
(** Which functor. `module g = cell;` is another name for the same one. *)

(** What a functor is written in, as the two in

    {v
    module outer(elem : Ord) {
        module inner(other : Ord) { ... }
        module own = inner(elem);            inner        Body_of outer
    }
    module a = outer(int_ord);               outer        File_top
    module p = a::inner(int_ord);            a::inner     Application, which is
                                                          outer(int_ord)
    v}

    The types of `inner` are others for other arguments of `outer`, so each
    application of `outer` has a functor `inner` of its own. Two applications
    with the same arguments have the same types, and so the same `inner`. *)
and written_in = File_top | Body_of of functor_ | Application of t

(** Which module an argument is, by whatever name it is given:

    {v
    module int_ord = #include "int_ord";           File
    module stdio = #include "<stdio.h>";           C_headers
    module down = reversed(int_ord);               Made_by reversed(int_ord)
    module ids : Ord = int_ord;                    Module, and not int_ord
    module map(elem : Ord) {
        module keys = sorted(elem);                Parameter, also for a module
                                                   in `elem`
        module falling = reversed(elem);           Made_by reversed(elem)
        module hidden : Ord = elem;                Module, in Body_of map
    }
    module a = map(int_ord);
    module c = sorted(a::falling);                 Made_by reversed(int_ord)
    module d = sorted(a::hidden);                  Module, in map(int_ord)
    v}

    What an application makes is known by the application, and not by where it
    is written. So `sorted(down)` and `sorted(a::falling)` are one application,
    and have the same types. A [Module] is known by where it is written, and by
    the application that it is in: `hidden` is one module for all the
    applications `map(int_ord)`, and another one for `map(long_ord)`. *)
and identity =
  | File of Module_id.t
  | C_headers of Header_id.t list
  | Made_by of t
  | Module of { instance : Instance_id.t; written_in : written_in }
  | Parameter of Instance_id.t

and t = private {
  incomparable : Incomparable.t;
      (** makes OCaml's [=] and [compare] raise for all that has an application
          in it. {!equal} and {!compare} are for that. *)
  functor_ : functor_;
  arguments : argument list;
  digest : Digest.t;
      (** of all that {!compare} looks at: two that are equal have the same *)
  text_digest : Digest.t;
      (** of the arguments, and of the functors around [functor_] with theirs,
          for the names in the C. It depends on the paths of files and not on
          where something is written, so a new line in a file does not change
          it. *)
  depth : int;
      (** how many applications are in one another here: 0 for `sorted(ints)`,
          and 1 for `sorted(reversed(ints))` *)
  is_in_functor : bool;  (** see {!val-is_in_functor} *)
  has_functor_of_parameter : bool;  (** see {!val-has_functor_of_parameter} *)
}
(** A functor and what it is applied to. {!make} makes them all.

    The argument of one can have another one in it, and that can be there more
    than once:

    {v
    module f2(e : Any, o : Any) {
        module down = rev(e);
        module keys = f1(down, e);       `down` and `e` are both modules of an
    }                                    application of `f3`, which has the same
    v}

    Written out, each would be as long as the two before it. So one is known by
    its [digest], which is made from those of the applications in it, and no
    function here goes through the same one twice. *)

and argument = {
  identity : identity;
  inside : segment list;
      (** Where it is in its file, for messages. For `sealed` of `main.clm` it
          is [[ Name "sealed" ]], and for a file it is [[]]. For a module that
          the body of a functor has, it is where it is in the body. What is
          [Made_by] an application is [[]] too. *)
}

(** A part of a path to what is in a file. *)
and segment =
  | Name of string  (** `sealed` *)
  | Applied of t  (** `cell(int_ord)` *)

(** What of a functor applies another one:

    {v
    // coll.clm
    module map(elem : Ord) { module keys = sorted(elem); }    Body_of map

    // lib.clmi
    module sorted(elem : Ord) : SetOf<Key = elem::Key>;
    // lib.clm
    module sorted = coll::sorted;                             Definition_of sorted
    v}

    The last one applies `coll::sorted` to the parameters of `lib::sorted`. *)
type user = Body_of of functor_ | Definition_of of functor_

type step = {
  user : user;
  leads_to : functor_;
  given_to : functor_ option;
      (** the functor that [user] applies to a module with [leads_to] in it. It
          is [None] if [user] applies [leads_to] itself. *)
}
(** That [user] leads to another functor. `map`, by its body, applies `sorted`.
    With

    {v module all(elem : Ord) { module ints = use(coll, elem); } v}

    `all` gives `coll::sorted` to `use`, if the module type of the parameter
    declares that functor. *)

val functor_of_user : user -> functor_
(** [functor_of_user user] is the functor that [user] is a part of. *)

val is_of_parameter : functor_ -> bool
(** [is_of_parameter functor_] is whether it is {!Declared_in_parameter}. *)

val equal_functors : functor_ -> functor_ -> bool
(** [equal_functors a b] is whether [a] and [b] are one declaration, as the
    `inner` in the body of `outer` and `a::inner` are. *)

val compare_functors : functor_ -> functor_ -> int
(** [compare_functors a b] is an order for maps and sets, where
    {!equal_functors} are the same. *)

val functors_around : functor_ -> functor_ list
(** [functors_around functor_] is the functors whose bodies [functor_] is
    written in, the innermost first: `outer` for `inner`. *)

val path : functor_ -> string list
(** [path functor_] is how its file names [functor_], for messages, with the
    functors and the modules around it: [[ "cell" ]], [[ "outer"; "inner" ]] or
    [[ "c"; "sorted" ]]. *)

val path_in_body : functor_ -> string list
(** [path_in_body functor_] is the names of the modules around [functor_] and
    its own, up to the file or the functor that it is written in:
    [[ "small"; "cell" ]] for `small::cell`. *)

module Functor_map : Map.S with type key = functor_
module Functor_set : Set.S with type elt = functor_

val functor_applied : t -> functor_
(** [functor_applied t] is the functor that [t] applies: `cell` for
    `cell(int_ord)`, and `inner` for `outer(int_ord)::inner(long_ord)`. *)

val equal : t -> t -> bool
(** [equal a b] is whether [a] and [b] are of one functor, with the same modules
    as arguments. The names do not count. *)

val compare : t -> t -> int

module Set : Set.S with type elt = t
module Map : Map.S with type key = t

val make : functor_ -> argument list -> t
(** [make functor_ arguments] is the application of [functor_] to [arguments].
*)

val is_in_functor : t -> bool
(** [is_in_functor t] is whether an argument of [t] is a parameter of a functor,
    or a module of its body, as in the `sorted(elem)` and `sorted(falling)`
    above. Its types are only in the body of that functor: an application of
    `map` has those of another one, as `sorted(int_ord)`. It is also so for the
    `inner(int_ord)` in the body of the functor that declares `inner`. *)

val has_functor_of_parameter : t -> bool
(** [has_functor_of_parameter t] is whether the functor of [t], or of an
    application in [t], is {!is_of_parameter}: `sorted(c::reversed(int_ord))`,
    where `c` is a parameter. *)

type mapped
(** What {!map_arguments} has made of each application, for one function. *)

val nothing_mapped : unit -> mapped

val map_arguments :
  ?mapped:mapped ->
  functor_:(functor_ -> functor_ option) ->
  (argument -> argument) ->
  t ->
  t
(** [map_arguments ~functor_ f t] is the functor of [t], applied to [f argument]
    for each argument of [t]. In `outer(elem)::inner(int_ord)` that is for
    `elem` too, and in `sorted(map(int_ord)::hidden)` it is for `int_ord`, and
    not for `hidden`.

    An argument that is [Made_by] an application is gone through in the same
    way. [functor_] says which functor is in the place of its own, if another
    is: `coll::reversed` for the `c::reversed` of a parameter `c`. The one of
    [t] itself stays.

    [map_arguments ~functor_ f] is a function that remembers what it has made of
    each application, and so are {!map_argument}, {!inside}, {!argument_inside}
    and {!functor_inside} with all but their last argument. *)

val map_argument :
  functor_:(functor_ -> functor_ option) ->
  (argument -> argument) ->
  argument ->
  argument
(** [map_argument ~functor_ f argument] is what {!map_arguments} makes of one
    [argument]: [f argument], or `reversed(f(int_ord))` for `reversed(int_ord)`,
    and `map(f(int_ord))::hidden` for `map(int_ord)::hidden`. *)

val of_functor : functor_ -> t -> t option
(** [of_functor functor_ t] is [t], or the application around it, that applies
    [functor_]. For `outer(int_ord)::inner(long_ord)` it is `outer(int_ord)` if
    [functor_] is `outer`, and [None] if it is neither `outer` nor `inner`. *)

type made_inside
(** What {!inside} has made of each application, for each [outer]. A body can
    have a chain of applications:

    {v
    module m1 = pair(m0, m0);
    module m2 = pair(m1, m1);              with all of `m1` in it
    v}

    Who asks for `m1` and then for `m2` gives the same one for both, or `m1` is
    gone through again. It is only for one [functor_] and [argument]. *)

val nothing_made_inside : unit -> made_inside

val inside :
  ?made_inside:made_inside ->
  outer:t ->
  functor_:(functor_ -> functor_ option) ->
  argument:(argument -> argument) ->
  t ->
  t
(** [inside ~outer ~functor_ ~argument t] is what [t], which the body of a
    functor names, is in [outer], an application of that functor. [argument]
    says what a parameter, a file or C headers are there, as an argument, and
    [functor_] is as for {!map_arguments}. A module of the body is that of
    [outer].

    {v
    module outer(elem : Ord) {
        module inner(other : Ord) { ... }
        module own = inner(elem);          t
    }
    module a = outer(int_ord);             outer

    a::own                                 outer(int_ord)::inner(int_ord)
    v} *)

val argument_inside :
  ?made_inside:made_inside ->
  outer:t ->
  functor_:(functor_ -> functor_ option) ->
  argument:(argument -> argument) ->
  argument ->
  argument
(** [argument_inside ~outer ~functor_ ~argument given] is what the argument
    [given], of an application in the body of a functor, is in [outer]:
    `reversed(int_ord)` for `reversed(elem)`, `map(int_ord)::hidden` for
    `hidden`, and [argument given] for a parameter. *)

val functor_inside :
  ?made_inside:made_inside ->
  outer:t ->
  functor_:(functor_ -> functor_ option) ->
  argument:(argument -> argument) ->
  functor_ ->
  functor_
(** [functor_inside ~outer ~functor_ ~argument named] is what [named], which the
    body of a functor names, is in [outer]: `outer(int_ord)::inner` for `inner`.
    A functor that is not written in the one of [outer] stays the same. *)

val argument_text : file_name:(Named_file.t -> string) -> argument -> string
(** [argument_text ~file_name argument] is the argument for a message, as
    `int_ord`, `main::sealed` or `<stdio.h>`. [file_name] says how a file is
    written, as {!Named_file.name} does. *)

val segment_text : file_name:(Named_file.t -> string) -> segment -> string
(** [segment_text ~file_name segment] is the segment for a message, as `sealed`
    or `cell(int_ord)`. In a deep one, as `a(b(c(d(e(ints)))))`, a number stands
    for what is far inside: `a(b(c(d(#5d41402a))))`. Two that differ have other
    texts. *)

val named_files : segment list -> Named_file.t list
(** [named_files segments] is the files that the text of [segments] names, which
    are those of the arguments. *)
