(** The package that a directory is in. *)

type t = {
  root : Path.t;  (** the directory with the `clam.toml` *)
  manifest : Manifest.t;
}

type error =
  | Not_in_a_package of Path.t  (** the directory *)
  | Invalid_manifest of { path : Path.t; reason : Manifest.error }

val main_file : Path.t
(** The root module of every package, from its {!t.root}. *)

val find : from:Path.t -> (t, error) result
(** Look for a `clam.toml` in a directory, which is absolute, and then in each
    one above it. *)

val pp_error : Format.formatter -> error -> unit
