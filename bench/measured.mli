(** What was measured of one benchmark, and the JSON that `bench.exe` writes for
    `compare.exe` to read. *)

type t = {
  name : string;
  nanoseconds : float;  (** of one run *)
  allocated_words : float;  (** by one run *)
}

val to_yojson : t list -> Yojson.Safe.t

val to_json : t list -> string
(** [to_json measured] is the text of [to_yojson measured]. *)

val of_json : string -> (t list, string) result
(** [of_json text] is what {!to_json} made [text] of. The result is an [Error]
    with a message if it did not. *)
