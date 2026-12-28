(** Creates packages, for `clam new` and `clam init`.

    `clam new hello` makes a program that runs:

    {v
    hello/
      .git/           unless it is in a repository already, or there is no git
      .gitignore      target/
      clam.toml       [package]
                      name = "hello"
      src/main.clm    prints "hello, world"
    v} *)

type error =
  | Already_exists of Path.t
  | Already_a_package of Path.t  (** the path of its `clam.toml` *)
  | Invalid_name of string
  | Git_failed of Path.t  (** the directory *)

val create : name:string option -> Path.t -> (Manifest.Name.t, error) result
(** [create ~name directory] creates a package in [directory], which must not
    exist. It is called [name], or else as the directory is. The result is that
    name. *)

val init : name:string option -> Path.t -> (Manifest.Name.t, error) result
(** [init ~name directory] is as [create], for a [directory] that may exist. The
    files there are kept, and only what is missing is made. If `target` is not
    ignored yet, it is added to `.gitignore`.

    If this fails half-way it can be run again: the `clam.toml`, which makes a
    directory a package, is written last. *)

val pp_error : Format.formatter -> error -> unit
