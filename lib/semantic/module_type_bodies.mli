(** Whether a place in a file is inside a module type that is written in braces:

    {v
    module type Ord {                inside: Key, Pair and compare
        type Key;
        type Pair = struct { Key a; Key b; };
        int compare(Key a, Key b);
    }
    module cell(elem : Ord) { ... }  outside
    v}

    A name that is defined there has no code: each module with the module type
    gives its own. *)

type t

val of_file : Driver.file -> t
(** [of_file file] finds the module types in braces in [file], once. *)

val holds : t -> Source.Offset.t -> bool
(** [holds t offset] is whether [offset] is in the braces of a module type. *)
