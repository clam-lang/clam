(** Whether a module has the names that a module type asks for.

    {v
    module type S {
        type T;
        int size(T* t);
        int width();
    }
    module m : S = a;

    a has             a::T a type       fine, whatever it stands for
                      a::size a type    `size` is a function in the module type
                      no a::width       missing `width`
    v}

    Only names are compared: `Interface` does the types, once it knows them. The
    module can have more than the module type asks for. But a module type inside
    it has to declare the same as the one in the module type, with nothing more
    on either side. *)

type awaited = {
  instances : Symbol.Instance_id.Set.t;
  functors : Module_contents.Functor_set.t;
}

type definitions = {
  defined_as : Module_contents.becomes;
      (** what this file defines each module as that its interface only
          declares: both names are for one module *)
  awaited : awaited;
      (** those that it has no right definition of. Nothing is known of them, so
          a name that has to be one of them is never wrong. *)
}
(** What a file knows so far of the modules that its interface declares. *)

val nothing_declared : unit -> definitions
(** [nothing_declared ()] is for a file whose interface declares no module, or
    that has none. *)

val await :
  loaded:Module_contents.Loaded.t ->
  Module_contents.t ->
  definitions ->
  definitions
(** [await ~loaded declared definitions] says that the interface declares
    [declared] by its module type, and that the file has no definition of it, or
    none that is right. That goes for each module that is declared in it too. *)

val define :
  loaded:Module_contents.Loaded.t ->
  declared:Module_contents.t ->
  implementation:Module_contents.t ->
  definitions ->
  definitions
(** [define ~loaded ~declared ~implementation definitions] says that [declared],
    with each module that is declared in it, is what [implementation] has. *)

val follow :
  loaded:Module_contents.Loaded.t ->
  definitions ->
  Module_contents.t ->
  Module_contents.t
(** [follow ~loaded definitions m] is the module that [m] is really, if the file
    defines [m], or what that is defined as in turn:

    {v
    lib.clmi    module t : Shape;
                module v : Shape;
    lib.clm     module a = #include "a";        `a` includes `lib`
                module v = shape;
                module t = a::lib::v;           `t` is `v`, and that is `shape`
    v}

    It is [m] if the file does not define that. No definition may lead back to
    where it starts, which [Modules.define_module] sees to, and [follow] raises
    if one does. *)

val with_modules_around :
  Module_contents.around option -> definitions -> definitions
(** [with_modules_around around definitions] says that each module and functor
    of the bodies around a functor is what [around] says, as if the file defined
    them. *)

val mismatches :
  loaded:Module_contents.Loaded.t ->
  asked_by:Module_contents_intf.Types.asked_by ->
  at:Source.Span.t ->
  definitions:definitions ->
  module_type:Module_contents.t ->
  implementation:Module_contents.t ->
  Source.Diagnostic.t list
(** [mismatches ~loaded ~asked_by ~at ~definitions ~module_type ~implementation]
    is what is wrong with giving [module_type] to [implementation], which is
    written at [at]. It is empty if nothing is, so far as [definitions] can say.
    All that is missing is in one error. The errors say that [asked_by] asks for
    the names. *)

val depends_on_awaited :
  loaded:Module_contents.Loaded.t ->
  at:Source.Span.t ->
  definitions:definitions ->
  module_type:Module_contents.t ->
  implementation:Module_contents.t ->
  bool
(** [depends_on_awaited ~loaded ~at ~definitions ~module_type ~implementation],
    for two that have no {!mismatches}, is whether that is only so because a
    module is still awaited. *)

val asked_for_more :
  loaded:Module_contents.Loaded.t ->
  definitions:definitions ->
  asked:Module_contents.t ->
  declared:Module_contents.t ->
  Errors.difference option
(** [asked_for_more ~loaded ~definitions ~asked ~declared] is the first name
    that the parameter [asked] of a functor asks for and that [declared], the
    one in the `.clmi`, does not promise. It is [None] if whatever fits
    [declared] fits [asked] too, as far as names can say.

    {v
    // coll.clmi
    module type Ord { type Key; int compare(Key a, Key b); }
    module cell(elem : Ord) : CellOf;

    // coll.clm
    module cell(e : { type Key; }) { ... }              None
    module cell(e : { type Key; int hash(Key k); })     `hash`
    v} *)
