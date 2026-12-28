(** Reads TOML into types. A decoder of a type says once which keys a table has,
    and any other key is an error. *)

type error =
  | Syntax of { position : (int * int) option; message : string }
      (** the line and the column *)
  | Missing_key of string list  (** one of these *)
  | Conflicting_keys of string * string
  | Unknown_key of string
  | Wrong_type of { key : string; expected : string }
  | Invalid_value of { key : string; value : string; rule : string }

type 'a t
(** Reads a value. *)

type 'a fields
(** Reads some of the keys of a table. *)

val text : rule:string -> (string -> 'a option) -> 'a t
(** A string that the function takes. [rule] says which those are. *)

val map : ('a -> 'b) -> 'a t -> 'b t

val list : 'a t -> 'a list t
(** An array. An error names an element by its index, as `members[0]`. *)

val required : string -> 'a t -> 'a fields

val one_of : (string * 'a t) list -> 'a fields
(** Exactly one of these keys. *)

val ( let+ ) : 'a fields -> ('a -> 'b) -> 'b fields

val table : 'a fields -> 'a t
(** A table with these keys and no others. *)

val run : 'a t -> string -> ('a, error) result
(** Read the text of a file. *)

val pp_error : Format.formatter -> error -> unit
(** On one line, or with each note on a line after it. *)
