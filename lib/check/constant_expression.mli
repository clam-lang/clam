(** Checks and evaluates an expression where the program needs a constant before
    the code around it is checked: in a type, and as the value of a `constexpr`
    constant.

    {v
    constexpr int LIMIT = 4;

    int main() {
        enum { SMALL = 1, LARGE = SMALL * LIMIT } size = SMALL;
        return (int)size;
    }
    v}

    `SMALL * LIMIT` is checked as any other expression, but in a module that has
    only the values of the names in it, and then evaluated:

    {v
    SMALL    an `int` of 1, as the body of the enum is being read
    LIMIT    an `int` of 4
    v}

    So this needs nothing of the function around it but what these names are,
    and at module level nothing of the types that are still being read.

    {!Constant} evaluates, and {!Expression} checks. *)

type around = {
  origin : Symbol.Body_id.origin;  (** of the file *)
  call : Constant.call;  (** runs a call of a `constexpr` function *)
  bodies : Interface.Elaborate.bodies;
      (** the structs and the enums that are known *)
  aligned_typedef : Ty.slot -> string option;
      (** the [aligned_typedef] of [Interface.declarations], for a message *)
}
(** What a constant needs of what is around it, beside the names in it. *)

(** {1 In a function} *)

val in_type : Target.t -> State.t -> Interface.Elaborate.constant
(** [in_type target st purpose e] is the value of [e], a constant in a type that
    is written in a function that [st] is checking, as the `N` of `int[N] xs`.
    It is the [constant] that [State.create] asks for. [purpose] says what it is
    for, for the message if it is none. *)

(** {1 At module level}

    Both functions are a part of what [Interface.read] asks for. See
    [Check.constexpr], which also has their errors. *)

val at_module_level : Target.t -> around -> Interface.constant_in_type
(** [at_module_level target around scope ~named purpose e] is the value of [e],
    a constant in a type that is written outside of functions, where [scope] has
    the names and [named] says what each is. *)

val initializer_ : Target.t -> around -> Interface.eval_const
(** [initializer_ target around scope ~named ~declared e] is the value of [e],
    the initializer of a `constexpr` constant of the type [declared]. *)
