(** Files for the ninja build tool.

    A file is made from its steps:

    {[
    let cc =
      Ninja.(
        rule ~name:"cc" [ words [ "cc" ]; flag "-c" inputs; flag "-o" output ])
    in
    Ninja.build cc ~output:(Path.of_string "a.o") [ Path.of_string "a.c" ]
    ]}

    Nothing given here is escaped or quoted by the caller. *)

(** {1 Commands} *)

type args
(** Some words of a command: none, one or several. *)

val words : ?prefix:string -> string list -> args
(** The shell takes each as it is, whatever is in it. The prefix goes before
    each, in the same word: [words ~prefix:"-l" [ "m"; "z" ]] is [-lm -lz]. *)

val paths : ?prefix:string -> Path.t list -> args

val flag : string -> args -> args
(** A word, and then the others: [flag "-o" output]. *)

val inputs : args
(** The files a step is given, without the [implicit] and [order_only] ones. *)

val output : args

val depfile : args
(** Where the command writes which files it read, as a C compiler does. A rule
    with this in its command has ninja read the file. *)

type var
(** What each step of a rule can give a value of its own. *)

val var : string -> var

val value : var -> args
(** The words that a step gives it, or none. *)

(** {1 Steps} *)

type rule

val rule :
  ?restat:bool -> ?description:args list -> name:string -> args list -> rule
(** A command, and a name for it in the file. With [restat], which is off by
    default, what follows a step is not run if the command left the output as it
    was. The description is what ninja prints for a step, by default the name
    and the inputs. *)

type build

val build :
  ?also:Path.t list ->
  ?implicit:Path.t list ->
  ?order_only:Path.t list ->
  ?set:(var * args list) list ->
  rule ->
  output:Path.t ->
  Path.t list ->
  build
(** Makes the output from the inputs. [also] is what else the command writes. A
    change to an [implicit] input runs it again, as for the others. An
    [order_only] one only has to be there first. *)

val phony : output:Path.t -> Path.t list -> build
(** A name for the inputs, which runs nothing. *)

(** {1 Files} *)

(** What ninja has no way to write. *)
type error =
  | Path of Path.t  (** with a [|] or a line break *)
  | Text of string  (** with a line break *)

val pp_error : Format.formatter -> error -> unit

val to_string :
  comment:string ->
  required_version:string ->
  build_dir:Path.t ->
  default:Path.t ->
  build list ->
  (string, error) result
(** The text of the file, with the rules that the steps use. Two different rules
    must not have one name. ninja keeps its own files in [build_dir], and makes
    [default] if it is not told what to make. *)
