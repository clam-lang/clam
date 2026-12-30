(** Which C header this is. It is for a module that is made of headers and is
    the argument of a functor ({!Application}). The declarations of all headers
    are of one module, {!Module_id.c}.

    A header is one file, however it is written:

    {v
    #include "inc/item.h"        in /home/me/app/main.clm
    #include "../inc/item.h"     in /home/me/app/ui/page.clm

    both are /home/me/app/inc/item.h
    v}

    Two files with the same text are two headers. *)

type t

(** How a header was found, which matters for one outside of the project. *)
type found =
  | From_directory
      (** from the directory of the file that includes it, as `"../lib/item.h"`,
          or a relative `-I`. It moves with the project. *)
  | At_fixed_place
      (** by an absolute path, as `<stdio.h>` in `/usr/include`. It stays where
          it is if the project moves. *)

val make : project_root:Path.t -> found:found -> Path.t -> t
(** [make ~project_root ~found file] is the header [file]. Both paths are
    absolute and have no symbolic links in them, or one file would be two
    headers. *)

val file : t -> Path.t

val text : t -> string
(** [text t] is a text that no other header has. It is a part of the names in
    the C, so it does not depend on where the project is:

    {v
    project in /home/me/app           text
    /home/me/app/inc/item.h           inc/item.h
    /home/me/lib/item.h               ../lib/item.h
    /usr/include/stdio.h              /usr/include/stdio.h
    v} *)

val compare : t -> t -> int
(** [compare a b] compares the files. *)
