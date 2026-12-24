(** What [SPEC.md] leaves to be decided about functor applications, each
    rejected with a diagnostic that says so. *)

val application_in_path : Machinery.state -> unit
(** At a [::] that follows [f(a)]: reports it and skips the names after it, in
    an error tree. *)

val application_as_argument :
  Machinery.state -> Machinery.mark -> first:int -> unit
(** At the [(] after a functor argument that starts at the mark, with the token
    position [first]: reports [g(x)] and wraps it in an error tree. *)
