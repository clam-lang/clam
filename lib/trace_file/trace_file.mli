(** Writes down where the time of a process goes, for a person to look at.

    The libraries mark what takes long with [Trace_core.with_span]. That does
    nothing until a program asks for a file here, which [clamc] and [clam] do if
    the variable `CLAM_TRACE` is set:

    {v
    CLAM_TRACE=spans clam run main.clm

    spans/clam-4211.json     ninja
    spans/clamc-4213.json    headers <stdio.h>, check, lower, ...
    v}

    Each process has a file of its own, with its id in the name, as one build
    starts many at the same time. They are in the format that
    {{:https://ui.perfetto.dev} Perfetto} opens. *)

val with_file_if_asked : program:string -> (unit -> 'a) -> 'a
(** [with_file_if_asked ~program f] is [f ()]. If `CLAM_TRACE` is the path of a
    directory, the spans of [f] are written to a file there whose name starts
    with [program]. The directory is made if it is not there. If the variable is
    not set or is empty, nothing is written. *)
