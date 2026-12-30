(** The file with the warnings of one module, which `clamc` writes and `clam`
    prints at the end of each build.

    It is not only text, as `clam` has to know where one warning ends: the same
    one can be in the files of two modules. This is so for the body of a
    functor, which gets C only where it is applied:

    {v
    // coll.clm                                   // one.clm
    module type Step { int step(); }              int step() { return 1; }
    module same(by : Step) {
        bool is_same(int n) { return n == n; }    // a.clm and b.clm each have
    }                                             module coll = #include "coll";
                                                  module one = #include "one";
                                                  module own = coll::same(one);

    a.warnings      comparison always has the same result, at coll.clm:3:34
    b.warnings      comparison always has the same result, at coll.clm:3:34
    v}

    Each warning in the file has a character after it that no text has, the
    record separator of ASCII. *)

val write : Path.t -> string list -> unit
(** [write path warnings] writes the text of each of [warnings] to [path], if
    they are not there already. *)

val read_all : Path.t list -> string list
(** [read_all paths] is the warnings in all the files at [paths], in order, and
    each text once. *)
