(** The checks of the language server, which run on a domain of their own so
    that the editor's messages are read while one runs.

    Each change to a file makes the files stale and starts a new revision. A
    fiber checks the files again when they are stale, in sweeps: a sweep checks
    each open file that is out of date, one after the other. A sweep that a
    change overtakes is left, and the next one checks the newer text:

    {v
    messages        open a.clm     change a.clm  change a.clm        hover a.clm
    revision        1              2             3                   (waits)
    sweeps          [check 1 .........]x  [check 3 ............]     a.clm
                                       |                          checked
                    left: revision 3 is newer                     answered
    v}

    Three changes give two sweeps, and the hover is answered from the text that
    it was asked about. All the work of the compiler is done by [on_worker], so
    that only one domain ever runs it: the compiler has state that two domains
    must not share, as the cache of C headers and the index of libclang. *)

type t

val create : sw:Eio.Switch.t -> _ Eio.Domain_manager.t -> t
(** [create ~sw domains] starts the domain that does the checks, from [domains].
    It stops when [sw] ends. *)

val changed : t -> unit
(** [changed t] says that the files have changed, so that the next sweep checks
    them again, and the one that is running is left. *)

val revision : t -> int
(** [revision t] is how many changes there have been. A sweep compares it with
    the one it started at to see that it has been overtaken. *)

val on_worker : t -> (unit -> 'a) -> 'a
(** [on_worker t f] is [f ()], run on the domain of the checks. The fiber waits
    and the others run meanwhile. What [f] raises is raised here. *)

val progressed : t -> unit
(** [progressed t] says that a sweep has checked a file, so that what waits for
    it in [await] looks again. *)

val await : t -> (unit -> bool) -> unit
(** [await t ready] waits until [ready ()]. It asks again after each change,
    each file that a sweep checks, and each sweep that ends. *)

val check_when_stale : t -> (revision:int -> unit) -> 'a
(** [check_when_stale t sweep] runs [sweep ~revision] each time the files are
    stale, with the revision that it checks, and never returns. [sweep] stops
    early when [revision t] has moved on. *)

val await_settled : t -> unit
(** [await_settled t] waits until a sweep has checked the files since the last
    change. *)
