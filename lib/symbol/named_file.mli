(** How a message names a file: a module of Clam, or a C header. *)

type t =
  | Module of Module_id.t  (** `node` *)
  | Header of Header_id.t  (** `<node.h>` *)

val name : t -> string
(** [name t] is the last part of the path, as `node` or `<node.h>`. Another file
    can have it too. *)

val text : t -> string
(** [text t] is the whole path, which no other file has. *)

val distinguishing_names : t list -> t -> string
(** [distinguishing_names files] is how one message names each of [files]. It is
    {!name}, but for those that have it in common, which get their paths from
    the innermost directory that has them all:

    {v
    files                                  names
    ui/node  shape                         node      shape
    app/ui/node  app/text/node  shape      ui/node   text/node  shape
    app/node  app/ui/node                  node      ui/node
    app/node  shared/node                  app/node  shared/node
    app/a/h.h  app/b/h.h                   <a/h.h>   <b/h.h>
    v}

    So the names do not depend on where that directory is, nor on which
    directory the compiler runs in. *)
