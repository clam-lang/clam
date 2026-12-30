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

type functor_ = {
  module_id : Module_id.t;
  start : int;  (** the offset of its declaration in the `.clm` of the module *)
  name : string;  (** for messages *)
}
(** Which functor. `module g = cell;` is another name for the same one. *)

(** Which module an argument is, by whatever name it is given:

    {v
    module int_ord = #include "int_ord";           File
    module stdio = #include "<stdio.h>";           C_headers
    module ids : Ord = int_ord;                    Module, and not int_ord
    module down = reversed(int_ord);               Module, another for each
                                                   application
    v} *)
type identity =
  | File of Module_id.t
  | C_headers of Path.t list
  | Module of Instance_id.t

type argument = { identity : identity; name : string  (** for messages *) }
type t = { functor_ : functor_; arguments : argument list }

val compare_functors : functor_ -> functor_ -> int
val equal_functors : functor_ -> functor_ -> bool

val equal : t -> t -> bool
(** [equal a b] is whether [a] and [b] are of one functor, with the same modules
    as arguments. The names do not count. *)

val compare : t -> t -> int

module Set : Set.S with type elt = t

val arguments_text : t -> string
(** [arguments_text t] is a text for the arguments of [t] that is another one
    for other arguments. It has the paths of files in it and nothing that
    depends on where something is written, so a new line in a file does not
    change it. *)

val text : t -> string
(** [text t] is the application for a message, as `cell(int_ord)`. *)
