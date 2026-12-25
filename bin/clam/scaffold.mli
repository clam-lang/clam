(** Creates packages. *)

type error =
  | Already_exists of Path.t
  | Already_a_package of Path.t  (** the path of its `clam.toml` *)
  | Invalid_name of string
  | Git_failed of Path.t  (** the directory *)

val create : name:string option -> Path.t -> (Manifest.Name.t, error) result
(** Create a package in a directory that must not exist. Its name is the
    directory's if none is given. *)

val init : name:string option -> Path.t -> (Manifest.Name.t, error) result
(** The same in a directory that may exist. Files that are there are kept. *)

val pp_error : Format.formatter -> error -> unit
