(** Finds the packages that a command such as `clam build` is about, from the
    directory that it was given in.

    {1 A walkthrough}

    This workspace has two packages:

    {v
    ws/
      clam.toml              [workspace]
                             members = ["geometry", "tools/plot"]
      geometry/
        clam.toml            [package]
                             name = "geometry"
        src/main.clm
      tools/plot/
        src/main.clm         no manifest, so it is named after its directory
    v}

    Say `clam build` is run in `ws/geometry/src`. [find] goes up from there:

    {v
    ws/geometry/src     no clam.toml
    ws/geometry         a package: could be a member of a workspace above
    ws                  a workspace, and `geometry` is one of its members
    v}

    So the project is that of `ws`, with `geometry` as the current package, and
    [select] gives `geometry` alone. In `ws` itself there is no current package,
    and [select] gives both.

    A package that no workspace above has as a member is a project of its own.
*)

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
      (** its directory has neither a `clam.toml` nor a `src/main.clm`, as when
          it is misspelt *)
  | Invalid_member_name of { workspace : Path.t; member : Path.t }
      (** it has no manifest, and its directory cannot give it a name *)
  | Member_is_a_workspace of { workspace : Path.t; member : Path.t }
  | Same_name of {
      workspace : Path.t;
      name : Manifest.Name.t;
      first : Path.t;
      second : Path.t;
    }  (** two members, which would share a directory in `target` *)
  | No_such_package of { name : Manifest.Name.t; project : t }

val main_file : package -> Path.t
(** [main_file package] is the path of its root module, from the {!t.root}. *)

val main_file_in : Path.t -> Path.t
(** [main_file_in directory] is the path of the root module of a package in
    [directory]: `src/main.clm` there. *)

val find : from:Path.t -> (t, error) result
(** [find ~from] is the project that [from] is in, which is an absolute path. It
    looks for a `clam.toml` in [from] and then in each directory above it.

    If the first one is that of a package, the first workspace above it is taken
    instead if the package is one of its members. All members of a workspace are
    read, so a mistake in one is an error also for the others. *)

val select : Manifest.Name.t option -> t -> (package list, error) result
(** [select name project] is the packages that a command is for: the one with
    [name], as `-p` gives it. Without a [name] it is the current package, or all
    of them if there is none. *)

val pp_names : Format.formatter -> package list -> unit
(** [pp_names ppf packages] prints their names as a sentence lists them:
    `geometry` and `plot`, each in backticks. *)

val pp_error : Format.formatter -> error -> unit
