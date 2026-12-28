(** The packages that a command given in a directory can be about. *)

type package = {
  directory : Path.t;  (** from the {!t.root} *)
  name : Manifest.Name.t;
}

type t = {
  root : Path.t;
      (** the directory of the workspace, or of a package that is in none. Every
          package is built here, with its files in `target`. *)
  packages : package Manifest.Name.Map.t;  (** at least one *)
  current : package option;  (** the one that the directory is in *)
}

type error =
  | Not_in_a_package of Path.t  (** the directory *)
  | Invalid_manifest of { path : Path.t; reason : Manifest.error }
  | No_members of { workspace : Path.t }
      (** the path of its `clam.toml`, here and below *)
  | Member_not_found of { workspace : Path.t; member : Path.t }
  | Invalid_member_name of { workspace : Path.t; member : Path.t }
      (** it has no manifest, and its directory cannot give it a name *)
  | Member_is_a_workspace of { workspace : Path.t; member : Path.t }
  | Same_name of {
      workspace : Path.t;
      name : Manifest.Name.t;
      first : Path.t;
      second : Path.t;
    }
  | No_such_package of { name : Manifest.Name.t; project : t }

val main_file : package -> Path.t
(** The root module, from the {!t.root}. *)

val main_file_in : Path.t -> Path.t
(** That of a package in this directory. *)

val find : from:Path.t -> (t, error) result
(** Look for a `clam.toml` in a directory, which is absolute, and then in each
    one above it. If it is that of a package, the first workspace above it is
    taken instead if the package is one of its members. A member with no
    `clam.toml` is named after its directory. *)

val select : Manifest.Name.t option -> t -> (package list, error) result
(** The package with this name. Without one, the current package, or else all of
    them. *)

val pp_names : Format.formatter -> package list -> unit
(** As they are listed in a sentence. *)

val pp_error : Format.formatter -> error -> unit
