(** What was measured of one benchmark, and the JSON that `bench.exe` writes for
    `compare.exe` to read. *)

type t = {
  name : string;
  nanoseconds : float;  (** of one run *)
  allocated_words : float;  (** by one run *)
}

val to_json : t list -> string

val of_json : string -> (t list, string) result
(** [of_json text] is what {!to_json} made [text] of. The result is an [Error]
    with a message if it did not. *)
