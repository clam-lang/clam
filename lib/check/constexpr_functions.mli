(** The `constexpr` functions of a file, which run where a constant is needed.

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

    The call of `twice` can come before its definition in the file, as in the
    length of an array above it, which `Interface` reads before any function is
    checked. It can also be in the body of another function that is being
    checked. So {!call} checks the function if that was not done yet, aside from
    what is being checked. When the types are all known, {!check_all} checks the
    rest, and the check of the other functions takes them as they are
    ({!after}).

    A call of a function that is being checked is a cycle, as `case itself(0):`
    in the body of `itself`. It is reported, so nothing here goes around in a
    circle. *)

(** Whether a call of a `constexpr` function runs where a constant is needed. *)
type calls =
  | Run of { steps : int; depth : int }
      (** with at most [steps] steps for each constant, and at most [depth]
          calls nested in it *)
  | Skip
      (** The names of the module have an error, or a module that it reaches has
          one, which can be in a type that a function has. So no function may be
          lowered. Such a call has no value, and nothing is said about it. *)

type source = { path : Path.t; text : string }
(** The `.clm` or the `.clmi` of a module, which a position in Core is of. *)

type of_modules = Symbol.Module_id.t -> Lowered_functions.t
(** The `constexpr` functions in the interface of each module that the file
    reaches: its `.clmi`, or its `.clm` if it has none. For a `.clm` that has a
    `.clmi`, its own module gives those of the `.clmi`. *)

type t

val create :
  calls ->
  source ->
  Modules.t ->
  resolved:Resolve.t ->
  of_modules:of_modules ->
  bodies:Interface.Elaborate.bodies ->
  Modules.body list ->
  t
(** [create calls source module_ ~resolved ~of_modules ~bodies written] is for
    the `constexpr` functions that [written], the bodies of [module_] outside of
    its functors, define. [bodies] has the structs that they use. None of them
    is checked yet. [of_modules] has the functions of other files that they and
    the constants of the file call. [resolved] has what each name in them means,
    and [source] is the file that they are written in. *)

val call : t -> State.t -> Constant.call
(** [call t st ~floating f args ~at] runs the call [at] of the function [f] with
    [args], where a constant is needed, with [floating] for the operators of
    floating types. It checks and lowers [f] first if that was not done yet, and
    so each function of the module that [f] calls. What is wrong with the body
    of one is reported to [st], once, and a call of it is then
    [Already_reported]. *)

type checked
(** Every `constexpr` function of a module, checked. It is a value, and no call
    changes it, so it can be kept with the types of the module
    ([Interface_artifact]). It does not have the path of the file, nor what was
    lowered, which has that path in it: a function is lowered again for the
    first call {!after}. *)

val check_all : t -> State.t -> checked
(** [check_all t st] checks the functions that no constant has called, and gives
    all of them. Call it when no constant is left that can call one. *)

(** {1 When all of them are checked} *)

val after :
  checked ->
  source ->
  of_modules:of_modules ->
  bodies:Interface.Elaborate.bodies ->
  t
(** [after checked source ~of_modules ~bodies] is for the calls in the other
    functions of the module and in its variables. They run as {!create} was
    told. [source] is the file again, [of_modules] is as for {!create}, and
    [bodies] has the structs of the whole module. *)

val for_others : checked -> source -> Interface.t -> Lowered_functions.t
(** [for_others checked source types] is the functions of [checked] that can
    run, for the files that include the module. [source] is the file that they
    are written in, and [types] are those that it knows. *)

val without_errors : checked -> Typed.fn list
(** [without_errors checked] is the functions of [checked] that can run, in the
    order of the file. *)

val kept : checked -> State.kept
(** [kept checked] is what the check of these functions leaves for that of the
    others. *)

val is_of_file : t -> Symbol.t -> bool
(** [is_of_file t symbol] is whether [symbol] is a `constexpr` function of the
    file of [t]. One that the `.clmi` of a `.clm` defines is not. *)

val function_ : t -> State.t -> Modules.t -> Ast.fn_decl -> Typed.fn option
(** [function_ t st names decl] is {!Function.check}, but for a function that
    {!after} was given it is what was found then, and nothing is reported again.
*)
