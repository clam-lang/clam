(** The `constexpr` functions of a module, which run where a constant is needed.

    {v
    constexpr int twice(int n) { return n * 2; }
    int four = twice(2);
    v}

    `twice` goes through these steps, each of them once, and each when it is
    needed:

    {v
    not checked  ---->  being checked  ---->  checked  ---->  lowered
                 body                                  call
    v}

    The call of `twice` can come before its definition in the file, or be in the
    body of another function that is being checked. So {!call} checks the
    function if that was not done yet, aside from what is being checked, and
    {!function_} gives what was found then.

    A call of a function that is being checked is a cycle, as `case itself(0):`
    in the body of `itself`. It is reported, so nothing here goes around in a
    circle. *)

(** Whether a call of a `constexpr` function runs where a constant is needed. *)
type calls =
  | Run of { steps : int; depth : int; file : Path.t; text : string }
      (** with at most [steps] steps for each constant, and at most [depth]
          calls nested in it. [file] is the `.clm` of the module and [text] its
          text, which a position in Core is of. *)
  | Skip
      (** An earlier phase has reported an error, which can be in a type that a
          function has, so no function may be lowered. Such a call has no value,
          and nothing is said about it. *)

type t

val create : calls -> Modules.t -> resolved:Resolve.t -> Modules.body list -> t
(** [create calls module_ ~resolved bodies] is for the `constexpr` functions
    that [bodies], those of [module_] outside of its functors, define. None of
    them is checked yet. [resolved] has what each name in them means. *)

val function_ : t -> State.t -> Modules.t -> Ast.fn_decl -> Typed.fn option
(** [function_ t st names decl] is {!Function.check}, but a `constexpr` function
    is checked at most once. If {!call} has checked it, this is what was found
    then, and nothing is reported again. *)

val call : t -> State.t -> Constant.call
(** [call t st f args ~at] runs the call [at] of the function [f] with [args],
    where a constant is needed. It checks and lowers [f] first if that was not
    done yet, and so each function that [f] calls. What is wrong with the body
    of one is reported to [st], once, and a call of it is then
    [Already_reported]. *)
