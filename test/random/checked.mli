(** Compiles programs that a test has made up, each of several files. *)

(** What the compiler says about a program. *)
type verdict =
  | Accepted
  | Rejected of { messages : string list; report : string }
      (** the message of each error, and the errors as `clamc` prints them *)
  | Raised of string  (** a mistake in the compiler, with the exception *)

val in_new_directory : (unit -> 'a) -> 'a
(** [in_new_directory f] calls [f] with an empty directory, which is the working
    directory until [f] ends and is then deleted. *)

val write : string -> string -> unit
(** [write name text] makes the file [name] in the working directory. *)

val check : string list -> verdict
(** [check files] checks each `.clm` file in [files] of the working directory as
    `clamc -fverify-intermediate-code -fsyntax-only` does, and gives the errors
    of all. *)

val lower : string -> (Core.t list, verdict) result
(** [lower file] is the Core that the C of [file] is made of, once `Mono` has
    been through it and it was checked: that of the module, and that of its
    applications if it has any. If there is none, it is what the compiler says,
    which is not {!Accepted}. *)

val compile : root:string -> string list -> (Path.t, string) result
(** [compile ~root others] is a program that starts at the `main` of the file
    [root], or what went wrong. It is made from the C of [root] and of [others]
    alone, which have to be all the files that have code of their own. *)
