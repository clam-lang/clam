(** `clam.toml`, which describes a package or a workspace. *)

module Name : sig
  type t

  val of_string : string -> t option
  (** [None] if it does not follow {!rule}. *)

  val to_string : t -> string

  val rule : string
  (** What a name may be, for people. *)

  module Map : Map.S with type key = t
end

type package = { name : Name.t }

type workspace = {
  members : Path.t list;
      (** the directories of its packages, each below that of the file *)
}

(** Each record is a table of the file, and each field is a key in it. *)
type t = Package of package | Workspace of workspace

type error

val pp_error : Format.formatter -> error -> unit
(** On one line, or with each note on a line after it. *)

val file_name : string

val parse : string -> (t, error) result
(** Read the text of a manifest. *)

val print : package -> string
(** The text of a manifest that {!parse} reads as the same package. *)
