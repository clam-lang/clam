type t = {
  type_of : Core.ty Symbol.Map.t;
      (** For an abstract type. If a module type has only `type Item;` and the
          module has `type Item = int;`, it is [int] here. *)
  body_of : Symbol.Body_id.t Symbol.Body_id.Map.t;
      (** for a struct, a union or an enum union: that of `shape::Point` for
          that of `s::Point` *)
  global_of : real_global Symbol.Map.t;
      (** for a function or a variable: `shape::sum` for `s::sum` *)
  adts : Core.adt Symbol.Body_id.Map.t;
      (** The members of every struct that was read. A module can use one that
          it does not see, as {!Mono} shows for `s : Shape;`. *)
}
(** What each thing that a module type gives a module is in the module that it
    is made from. What is not in it stands for itself.

    Each of the first three has only the next step, as in this program, where
    `shape` and `Shape` are those of {!Mono}:

    {v
    module s : Shape = shape;
    module t : Shape = s;

    t::sum   ---->   s::sum   ---->   shape::sum   ---->   not in global_of
    t::Point ---->   s::Point ---->   shape::Point ---->   not in body_of
    v}

    {!Lookup} follows a name to the end. *)

(** What a function or a variable stands for. *)
and real_global =
  | Clam_symbol of Symbol.t
      (** One that is written in Clam: for `s::sum` it is `shape::sum`. It can
          be of a module like `s` too, and then stands for another one. *)
  | C_global of { global : Core.global; header : C_include.entity option }
      (** One of C's, where the way ends. Say `s` is made from a module of
          `<stdio.h>`, and its module type has `puts`. Then `s::puts` is the
          `puts` of C, and [header] is what the generated C has to include for
          it. [header] is [None] for a function that Clam declares with
          `extern`. *)
