(** What a function or a variable stands for. *)
type real_global =
  | Clam_symbol of Symbol.t
      (** One that is written in Clam: for `s::sum` it is `shape::sum`. It can
          be of a module like `s` too, and then stands for another one. *)
  | C_global of { global : Core.global; header : C_include.entity option }
      (** One of C's, where the way ends. Say `s` is made from a module of
          `<stdio.h>`, and its module type has `puts`. Then `s::puts` is the
          `puts` of C, and [header] is what the generated C has to include for
          it. [header] is [None] for a function that Clam declares with
          `extern`. *)

type names = {
  type_of : Core.slot Symbol.Map.t;
      (** For an abstract type, as the place that holds one. If a module type
          has only `type Item;` and the module has `type Item = int;`, it is
          [int] here. So it is for one of a `.clmi`, once the `.clm` has been
          read. *)
  body_of : Symbol.Body_id.t Symbol.Body_id.Map.t;
      (** for a struct, a union or an enum union: that of `shape::Point` for
          that of `s::Point` *)
  global_of : real_global Symbol.Map.t;
      (** for a function or a variable: `shape::sum` for `s::sum` *)
}
(** What each thing that a module type gives a module is in the module that it
    is made from.

    Each has only the next step, as in this program, where `shape` and `Shape`
    are those of {!Mono}:

    {v
    module s : Shape = shape;
    module t : Shape = s;

    t::sum   ---->   s::sum   ---->   shape::sum   ---->   not in global_of
    t::Point ---->   s::Point ---->   shape::Point ---->   not in body_of
    v}

    {!Lookup} follows a name to the end. *)

type application = {
  application_id : Symbol.Application.t;
  owner : Symbol.Owner.t;
      (** of the functions and variables that it makes: [Module [ "a" ]] *)
  applied_by : Symbol.Application.user option;
      (** the functor that it is a part of, or [None] for one at the top of a
          file *)
  functor_in : Symbol.Instance_id.t option;
      (** the module that the functor is in, if an application makes that. The
          body of the functor uses the variables of this one: those of `a` for
          `module p = a::inner(int_ord);`. *)
  arguments : names;  (** what each name of a parameter is in the argument *)
  argument_of : Symbol.Application.argument Symbol.Instance_id.Map.t;
      (** the argument for each parameter, and for each module in one *)
  made : Symbol.t Symbol.Map.t;
      (** the function or variable that it makes for each that the functor
          shows: `a::holds` for the `holds` of `cell` *)
  abstract_types : Symbol.t list;
      (** the types that the functor shows with no definition, by their names in
          the functor *)
  functors : given_functor Symbol.Application.Functor_map.t;
      (** what each functor of a parameter is in the argument *)
}

and given_functor = {
  instance_id : Symbol.Instance_id.t;  (** the module that it makes *)
  makes : names;
      (** what each name that the functor of the parameter declares is in what
          [application] makes *)
  application : application;
      (** the functor of the argument, applied to the parameters of the other:
          `coll::sorted(elem)`, for a `c::sorted` with the parameter `elem` *)
}
(** An application of a functor, as `module a = cell(int_ord);`. What the names
    of `a` stand for is found from what those of `cell` do. *)

type t = {
  names : names;  (** What is not in it stands for itself. *)
  applications : application Symbol.Instance_id.Map.t;
      (** by the module that each makes *)
  argument_of : Symbol.Application.argument option Symbol.Instance_id.Map.t;
      (** For a module that a `.clmi` only declares, which module it is as the
          argument of a functor. It is [None] until the `.clm` has been read.

          For a parameter in the definition of a functor that the `.clmi`
          declares, it is the parameter there. *)
  functors : given_functor Symbol.Application.Functor_map.t;
      (** For a functor in such a parameter, what it is in the parameter that
          the `.clmi` has. *)
  adts : Core.adt Symbol.Body_id.Map.t;
      (** The members of every struct that was read, also of those in the bodies
          of functors. A module can use one that it does not see, as {!Mono}
          shows for `s : Shape;`. *)
  declare_functors : Symbol.Module_id.Set.t;
      (** The modules whose `.clmi` declares a functor without its body. What
          the names of such a functor stand for is only in the `.clm`. *)
}
(** What is known of the modules that have been read. *)

let first _ a _ = Some a

let union_names a b =
  {
    type_of = Symbol.Map.union first a.type_of b.type_of;
    body_of = Symbol.Body_id.Map.union first a.body_of b.body_of;
    global_of = Symbol.Map.union first a.global_of b.global_of;
  }

(** [union a b] is what [a] and [b] know. Where both have something, that of [a]
    counts. *)
let union a b =
  {
    names = union_names a.names b.names;
    applications =
      Symbol.Instance_id.Map.union first a.applications b.applications;
    argument_of =
      Symbol.Instance_id.Map.union
        (fun _ a b -> Some (if Option.is_some a then a else b))
        a.argument_of b.argument_of;
    functors = Symbol.Application.Functor_map.union first a.functors b.functors;
    adts = Symbol.Body_id.Map.union first a.adts b.adts;
    declare_functors =
      Symbol.Module_id.Set.union a.declare_functors b.declare_functors;
  }
