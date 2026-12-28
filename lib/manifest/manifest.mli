(** `clam.toml`, which describes a package or a workspace.

    A package is one program, with its root module in `src/main.clm`. Its file
    gives it a name:

    {v
    [package]
    name = "geometry"
    v}

    [parse] reads this as [Package { name }], where [name] is `geometry`.

    A workspace is several packages that are kept together. Its file lists the
    directories that they are in:

    {v
    [workspace]
    members = ["geometry", "tools/plot"]
    v}

    [parse] reads this as [Workspace { members }], with the two paths. The
    packages themselves are not looked at here: `Project`, in `clam`, does that.

    A file is one or the other, and any other key in it is an error:

    {v
    [package]                clam.toml: unknown key `package.version`
    name = "geometry"
    version = "1.0"

    [package]                clam.toml: invalid `package.name`: `1st`
    name = "1st"                 = note: a name starts with a letter, and has
                                         only letters, digits, `-`, and `_`
    v} *)

module Name : sig
  type t
  (** The name of a package, such as `hello-2_x`. It is also the name of its
      executable and of a directory, so not every text is one. *)

  val of_string : string -> t option
  (** [of_string text] is [None] if [text] does not follow {!rule}. *)

  val to_string : t -> string

  val rule : string
  (** What a name may be, as a sentence for people. *)

  module Map : Map.S with type key = t
end

type package = { name : Name.t }

type workspace = {
  members : Path.t list;
      (** the directories of its packages, from that of the file. Each is below
          it: `../other`, `/other` and `.` are errors. *)
}

(** What a `clam.toml` says. Each record is a table of the file, and each field
    is a key in it. *)
type t = Package of package | Workspace of workspace

type error

val pp_error : Format.formatter -> error -> unit
(** [pp_error ppf error] prints [error] on one line, or with each note on a line
    after it. It does not name the file. *)

val file_name : string
(** [clam.toml] *)

val parse : string -> (t, error) result
(** [parse text] reads the text of a `clam.toml`. *)

val print : package -> string
(** [print package] is the text of a `clam.toml` that {!parse} reads as
    [package]. *)
