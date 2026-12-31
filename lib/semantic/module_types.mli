(** Finds where a module type is written:

    {v
    module type Counter {                  `Counter`, and `Step` in it
        module type Step { int by; }
        int next();
    }
    module type Again = Counter;           a name for `Counter`, and not another
    module one : Counter { ... }
    v}

    For the cursor on the `Counter` of `one`, that is line 1. *)

type t = {
  file : Driver.file;
  name : Token.t;
  declares : Modules.t;  (** what it declares, by which it is found *)
}

val in_file : Driver.file -> t list
(** [in_file file] is each module type that [file] writes in braces, or makes as
    `S<N = T>`, and that has a name there. It can be in a module, a functor or
    another module type. *)

type index
(** The module types that some files write, by what they declare. *)

val index : Driver.file list -> Instances.index -> index
(** [index files instances] is the module types that [files] write, with
    [instances], the modules that they make. *)

val written_as : index -> name:string -> Modules.t -> t option
(** [written_as index ~name declares] is the module type that [declares] is,
    which a path that ends in [name] has found. One that is in an instance is
    not written there, as the `Step` of `one` above. It is found in what that is
    made from. *)
