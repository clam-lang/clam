(** What [linol] reads its messages from and writes them to: Eio flows.

    [linol] takes a module for IO, so that it can work with several libraries.
    With Eio, a fiber that waits for input lets the others run, so the server
    can answer a request while it waits for the next message. Values are not
    wrapped: an ['a t] is an ['a].

    [linol-eio] has such a module too, but it cannot read a message of more than
    1 MB, and the text of a large file is sent in one. *)

type input
(** A flow that messages are read from, with what was read ahead of them. *)

type output
(** A flow that messages are written to. One message is written at a time, as
    several fibers write. *)

val input : _ Eio.Flow.source -> input
val output : _ Eio.Flow.sink -> output

include
  Linol.IO
    with type 'a t = 'a
     and type env = unit
     and type in_channel = input
     and type out_channel = output
