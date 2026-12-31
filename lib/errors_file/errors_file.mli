(** The file with the errors that stopped `clamc`, from which `clam` finds those
    that nobody has printed.

    In a build, each step prints only the errors of its own module, as each
    module that is included is a step too. So nothing is printed twice. But a
    step can also be stopped by an error in another file that the step of that
    file does not find. It would then fail without a word:

    {v
    // main.clm                              // lib.clm
    module lib = #include "lib";             type T = int;

    the step of main.clm    fails, for an error in lib.clm
    the step of lib.clm     finds nothing
    v}

    So a step that prints no error writes those in other files here, with their
    texts. A step that prints some writes only which they are:

    {v
    step       main.errors            lib.errors             clam prints
    ---------  ---------------------  ---------------------  ----------------
    as above   In_other_file, 1:12    (not there)            the error
    both fail  In_other_file, 1:12    Printed, 1:12          nothing more
    v} *)

type place = { file : Path.t; start : Source.Offset.t option; message : string }
(** What makes an error the same one in two steps: its file, the offset where it
    starts, or [None] if it is about the whole file, and its message. The notes
    are not a part of it, as each step can say them in another way: a cycle of
    includes starts at the module that is compiled. *)

type entry =
  | Printed of place  (** The step has printed this error itself. *)
  | In_other_file of { place : place; text : string }
      (** The step has not printed it, and [text] is what to print. *)

val place : file:Path.t -> Source.Diagnostic.t -> place
(** [place ~file diagnostic] is where [diagnostic] is in [file]. Two paths to
    one file give the same. *)

val write : Path.t -> entry list -> unit
(** [write path entries] writes [entries] to the file at [path]. *)

val read_unprinted : Path.t list -> string list
(** [read_unprinted paths] is the texts of the errors in the files at [paths]
    that no step has printed, in order, and each error once. *)
