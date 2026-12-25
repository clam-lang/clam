(** The part of the C of a module that a test shows. *)

val without_prelude : string -> string
(** Without what every module starts with. *)

val portable : directory:string -> string -> string
(** The same in every checkout: without the hash of a module's path that each
    name has, as in `clam_main_f`, and with the paths of headers relative to the
    module's directory. *)
