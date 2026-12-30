(** The files that one run of the driver has read, with what is wrong in each.

    A file is recorded when it is finished, so it comes after those that it
    includes. For a `main.clm` that includes `key.clm`:

    {v
    record    key.clm     no diagnostics
    record    main.clm    a mismatched type
    add       key.clm     what is found in it later, as in a functor's body

    in_order  key.clm, main.clm
    v}

    There can be thousands of files, so each is found by its path. *)

type source = {
  path : Path.t;
  text : string;
  diagnostics : Source.Diagnostic.t list;  (** sorted by position *)
}

type t

val empty : t
(** Has no file in it. *)

val record : source -> t -> t
(** [record source t] is [t] with [source] as the last file. It takes the place
    of an earlier one with the same path. *)

val add_diagnostics : Path.t -> Source.Diagnostic.t list -> t -> t
(** [add_diagnostics path diagnostics t] is [t] with [diagnostics] put among
    those of the file at [path], which keeps its place. It is [t] if there is no
    such file. *)

val find : Path.t -> t -> source option
(** [find path t] is the file that was recorded with [path]. *)

val in_order : t -> source list
(** [in_order t] is every file, the one that was recorded first at the start. *)

val have_errors : t -> bool
(** [have_errors t] is whether a file has a diagnostic that is an error, and not
    only a warning. *)
