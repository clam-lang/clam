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

val mismatches :
  at:Source.Span.t ->
  defined_as:Instance.becomes ->
  module_type:Module_contents.t ->
  implementation:Module_contents.t ->
  Source.Diagnostic.t list
(** [mismatches ~at ~defined_as ~module_type ~implementation] is what is wrong
    with giving [module_type] to [implementation], which is written at [at]. It
    is empty if nothing is. All that is missing is in one error.

    [defined_as] is what this file defines each module as that its interface
    only declares, as both names are for one module. *)
