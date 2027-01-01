type t

external register : unit -> unit = "clam_incomparable_register"

(* Once, and before anything is made: a program can read one that another program
   wrote. Each call would add to a list that the runtime never shortens. *)
let () = register ()

external make : unit -> t = "clam_incomparable_make"
