(** Reads a TOML file into OCaml values, and says what is wrong with it.

    A decoder says what is expected at one place of the file. Small decoders are
    put together into one for the whole file. As an example, a file with one key
    whose value is one of two words:

    {[
    type color = Red | Green
    type pen = { color : color }

    let color =
      text ~rule:"a color is `red` or `green`" (function
        | "red" -> Some Red
        | "green" -> Some Green
        | _ -> None)

    let pen =
      table
        (let+ color = required "color" color in
         { color })
    ]}

    This is what [run pen] gives for some files, with an error as [pp_error]
    prints it:

    {v
    color = "red"       Ok { color = Red }
    color = "blue"      invalid `color`: `blue`
                            = note: a color is `red` or `green`
    color = 1           expected `color` to be a string
    colour = "red"      unknown key `colour`
    (nothing)           missing key `color`
    v}

    A key that no decoder asks for is an error, so that one which is misspelt is
    not ignored. Reading stops at the first error.

    An error names a key by its whole path: `package.name` is the key `name` in
    the table `[package]`, and `workspace.members[1]` is the second element of
    an array. The library that parses TOML keeps no positions, so only an error
    in the syntax has a line. *)

type error =
  | Syntax of { position : (int * int) option; message : string }
      (** The file is not TOML. The position is the line and the column, if they
          are known. *)
  | Missing_key of string list  (** one of these has to be there *)
  | Conflicting_keys of string * string  (** only one of the two can be *)
  | Unknown_key of string
  | Wrong_type of { key : string; expected : string }
      (** [expected] reads as the end of a sentence: [a string] *)
  | Invalid_value of { key : string; value : string; rule : string }
      (** a string that {!text} did not take. [rule] says which it takes. *)

(** {1 Decoders} *)

type 'a t
(** Reads one TOML value, such as a string or a whole table, as an ['a]. *)

type 'a fields
(** Reads some of the keys of a table as an ['a]. {!table} makes a decoder of
    it. *)

val text : rule:string -> (string -> 'a option) -> 'a t
(** [text ~rule of_string] reads a string with [of_string]. If that is [None],
    the error has [rule], a sentence for people that says which strings are
    right. *)

val map : ('a -> 'b) -> 'a t -> 'b t
(** [map f decoder] is [decoder] with [f] applied to what it reads. *)

val list : 'a t -> 'a list t
(** [list element] reads an array, and each thing in it with [element]. *)

(** {1 The keys of a table} *)

val required : string -> 'a t -> 'a fields
(** [required key decoder] reads the value of [key] with [decoder]. The key has
    to be there. *)

val one_of : (string * 'a t) list -> 'a fields
(** [one_of choices] reads the one key of [choices] that the table has, with the
    decoder beside it. None of them is a [Missing_key], and two of them are
    [Conflicting_keys]. *)

val ( let+ ) : 'a fields -> ('a -> 'b) -> 'b fields
(** [let+ x = fields in e] reads [fields] and gives [e], which can use what was
    read as [x]. *)

val table : 'a fields -> 'a t
(** [table fields] reads a table that has the keys of [fields] and no others. An
    unknown key is reported before one that is missing. *)

(** {1 Running one} *)

val run : 'a t -> string -> ('a, error) result
(** [run decoder text] reads [text], which is that of a whole file. *)

val pp_error : Format.formatter -> error -> unit
(** [pp_error ppf error] prints [error] on one line, or with each note on a line
    after it. *)
