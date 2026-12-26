(** What is known at the point that control has reached, as a function is
    checked from its start to its end. *)

type t

type facts
(** What is known at one point. *)

type point
(** A place that control comes to from several others. *)

val create : unit -> t

val start : t -> unit
(** At the start of a function: nothing is known. *)

val here : t -> facts

val go_on : t -> facts -> unit
(** Control goes on from where these facts hold. *)

val stop : t -> unit
(** Control does not go on, as after `return`. What comes next is checked with
    what was known, and is not counted where control joins. *)

val point : t -> point

val goto : t -> point -> unit
(** Control goes there from here, and does not go on. *)

val arrive : t -> point -> unit
(** Control comes from every [goto] so far, and from what is just before. *)

val either : facts -> facts -> facts
(** What holds when control comes from one or the other. *)

val branch : t -> facts * (unit -> 'a) -> facts * (unit -> 'b) -> 'a * 'b
(** Check the first and then the second, each from where its facts hold. Control
    goes on from the end of either. *)

val is_reachable : t -> bool

(** {1 Falling through}

    Whether each path to here has said, with `[[fallthrough]];`, that it goes on
    to the next case of a `switch`. *)

type fallthrough = Unmarked | Marked

val mark_fallthrough : t -> unit

val falls_through : t -> fallthrough option
(** At the end of a case: how control goes on to the next, if it does. *)

val enter_case : t -> unit
(** The next case starts, and nothing in it has said so yet. *)

(** {1 Variables} *)

val declare : t -> Symbol.t -> unit
(** It has no value yet. *)

val assign : t -> Symbol.t -> unit
(** It has a value, which may be null. *)

val is_unset : t -> Symbol.t -> bool
(** Whether some path to here has given it no value. *)

val with_present : Symbol.t -> facts -> facts
(** It has been found not to be null. *)

val is_present : t -> Symbol.t -> bool

val forget : t -> Symbol.Set.t -> unit
(** These may have been assigned to, as at the start of a loop that does so. *)
