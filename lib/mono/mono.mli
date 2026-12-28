(** Puts what a module is made from in the place of what its module type calls
    it. After `module s : Shape = shape;`, [s] has a [Point] and a [sum] of its
    own to every phase before this one, and in the result there are only those
    of [shape]. *)

type realized = {
  type_of : Core.ty Symbol.Map.t;
  body_of : Symbol.Body_id.t Symbol.Body_id.Map.t;
  global_of : real_global Symbol.Map.t;
}
(** What each symbol and body stands for, which can stand for another one. *)

and real_global =
  | Clam_symbol of Symbol.t
      (** A function or variable written in Clam: [s::sum] is [shape::sum]. That
          can be of a module like [s] too, and stand for another one. *)
  | C_global of { global : Core.global; header : C_include.entity option }
      (** One of C: [s::puts] is C's [puts], if the module that [s] is made from
          has it from [<stdio.h>]. [header] is [None] for one that is declared
          in Clam, with no header. *)

val run : realized -> Core.t -> Core.t
(** The same program, with what each thing in [realized] stands for in its
    place: a call of [s::sum] is one of [shape::sum]. *)
