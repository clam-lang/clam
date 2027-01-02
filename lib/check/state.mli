(** What checking one module accumulates, and the helpers that every part of the
    checker uses to report and to make nodes of the typed tree.

    {v
    fixed for the module            grows as functions are checked
    ------------------------------  --------------------------------------
    target, resolved, module_id     locals, local_types, constants
    declarations                    diagnostics, next_label, flow, and the
                                    bodies that [elaborate] has met
    v}

    [locals] keeps those of earlier functions. They cannot be confused, as each
    is known by its symbol and not by its name. *)

module Diagnostic = Source.Diagnostic
module Diagnostics = Source.Diagnostics
module Symbols = Symbol.Map

(** What a `type` in a function names. It is [Being_defined] while its own
    definition is read, so that `type T = T*;` is found and reported. *)
type local_type = Being_defined | Defined of Ty.slot

(** How far the evaluation of a constant that a function declares is. It is
    [Being_evaluated] while its own initializer is checked, as for the second
    `N` of `constexpr int N = N + 1;`, which is a cycle. *)
type local_constant =
  | Being_evaluated of { name : Source.Span.t }
      (** [name] is where the constant is declared *)
  | Evaluated of Interface.constant option
      (** [None] when what is wrong was reported *)

type unknown_member = {
  name : Source.Span.t;  (** the `z` of `p.z` *)
  base : Ty.t;
      (** the type of `p`, as `Point**` or `Point*?`, also if `p` has no value
          yet *)
}
(** A name after a `.` that no member was found for. *)

type kept = {
  locals : Ty.slot Symbols.t;
  constants : local_constant Symbols.t;
  names : Named.name list;
  unknown_members : unknown_member list;
  next_label : int;
}
(** What the check of some functions of a module leaves for that of the others:
    the `constexpr` functions are checked while the types are still being read,
    and the others when all of them are known. *)

type t = {
  target : Target.t;
  resolved : Resolve.t;  (** the symbol of each name *)
  loaded : Modules.Loaded.t;  (** the files that the module reaches *)
  declarations : Interface.declarations;
      (** what the module's own names are, and those of what it includes *)
  module_id : Symbol.Module_id.t;  (** the file that is checked *)
  diagnostics : Diagnostics.t;
  mutable elaborate : Interface.Elaborate.t;
      (** turns the types that are written in functions into a [Ty.t]. Only
          {!owned_by} changes it. *)
  mutable locals : Ty.slot Symbols.t;
      (** the parameters and variables of every function checked so far *)
  mutable local_types : local_type Symbols.t;
      (** what each `type` in a function names *)
  mutable constants : local_constant Symbols.t;
      (** the enumerators and the `constexpr` constants declared in every
          function checked so far *)
  mutable being_read : (unit -> Integer.typed_value option) Symbols.t;
      (** the enumerators of the bodies in functions that have begun to be read,
          by [Interface.Elaborate.Being_read]. Until its body ends, `A` in
          [enum { A = 1, B = A * 2 }] is an `int`, and not yet in [constants].
      *)
  mutable next_label : int;
  mutable names : Named.name list;
      (** what each name of a member or a case in a function stands for, the
          last that the check met first. Only {!name_member} changes it. *)
  mutable unknown_members : unknown_member list;
      (** the last that the check met first. Only {!note_unknown_member} changes
          it. *)
  mutable casts : Ty.t Source.Span.Map.t;
      (** the type of each cast checked so far, by the place of its `(`. Only
          {!note_cast} changes it. *)
  flow : Flow.t;  (** what is known at the point the check has reached *)
  addressed : Symbol.Set.t Lazy.t;
      (** the variables whose address is taken, so that what they hold can
          change where no assignment to them is written *)
  call : Constant.call;
      (** runs a call of a `constexpr` function where a constant is needed *)
}

val nothing_kept : kept
(** [nothing_kept] is for the first functions of a module. *)

val create :
  Target.t ->
  Symbol.Module_id.t ->
  loaded:Modules.Loaded.t ->
  resolved:Resolve.t ->
  declarations:Interface.declarations ->
  bodies:Interface.Elaborate.bodies ->
  constant:(t -> Interface.Elaborate.constant) ->
  call:(t -> Constant.call) ->
  addressed:Symbol.Set.t Lazy.t ->
  kept:kept ->
  t
(** [create target module_id ~loaded ~resolved ~declarations ~bodies ~constant
     ~call ~addressed ~kept] is the state for checking functions of [module_id]
    after those that left [kept]. [loaded] has the files that the module
    reaches. [bodies] has those of the types in [declarations], and gets those
    of the functions. [constant st] evaluates the length of an array and the
    value of an enumerator in a function, with the names that [st] knows, as for
    [Interface.Elaborate.create]. [call st] runs a call of a `constexpr`
    function where a constant is needed, which can check that function with [st]
    first. *)

val is_in_functor : t -> bool
(** [is_in_functor st] is whether the body of a functor is being checked, as
    {!owned_by} says. *)

val owned_by : t -> Symbol.Owner.t -> (unit -> 'a) -> 'a
(** [owned_by st owner f] is [f ()], for checking the body of a functor. A
    struct or an enum that is written in a function while [f] runs belongs to
    [owner], and not to the file:

    {v
    module pair(elem : Ord) {
        int count(elem::Key key) {
            struct { elem::Key key; int count; } local = { key, 1 };
            return local.count;
        }
    }
    v}

    The struct of `local` has a member whose size is not known before `pair` is
    applied, so [Lower] must leave it out, as it does all of [owner]. *)

val aside : t -> Symbol.Owner.t -> (unit -> 'a) -> 'a
(** [aside st owner f] is [f ()], for checking a function of [owner] while
    another function can be half checked, as the one with `int[twice(2)] cells;`
    in it is when `twice` is checked. What is known in that one, and the structs
    in it that are not finished, are as before when [f] is done. *)

val new_label : t -> Typed.label
(** [new_label st] is a label for a loop or a `switch` that no other has. *)

(** {1 Names at the top level} *)

val top_level :
  t -> Modules.t -> Token.t option -> (Symbol.t * Interface.kind) option
(** [top_level st module_ token] is the symbol and the type that `Interface`
    gave the function or the variable that [token] declares at the top level of
    [module_]. It is [None] when its declaration has been reported. *)

val is_type : t -> Symbol.t -> bool
(** [is_type st symbol] is whether [symbol] is a type, of a function or of the
    top level. *)

(** {1 Types} *)

val bodies : t -> Interface.Elaborate.bodies
(** [bodies st] is what {!structs} and {!enums} look in. *)

val structs : t -> Ty.structs
(** [structs st] has the members of each struct, union and enum union: those of
    the interface and those met in functions so far. It is for looking one up
    during the check. What the check found in all is in {!finish}. *)

val members_are_known : t -> Ty.Body_id.t -> bool
(** [members_are_known st id] is whether {!structs} has the members of [id] and
    of what it holds, as [Interface.Elaborate.members_are_known] has it. *)

val is_assignable : t -> Ty.slot -> bool
(** [is_assignable st slot] is whether nothing in [slot] is `const`, as
    [Value_facts.is_assignable] has it. *)

val has_zero : t -> Ty.t -> bool
(** [has_zero st ty] is whether [{}] can stand for a [ty], as
    [Value_facts.has_zero] has it. *)

val has_size_zero : t -> Ty.t -> bool
(** [has_size_zero st ty] is whether a value of [ty] takes no room, as
    [Value_facts.has_size_zero] has it. *)

val layout_of : t -> Ty.t -> Layout.t option
(** [layout_of st ty] is the size and the alignment of a [ty], or [None] if it
    is not known what is in one, as {!Interface.Elaborate.layout_of} says. A
    pointer can point to such a type. *)

val layout_of_complete : t -> Ty.t -> Layout.t
(** [layout_of_complete st ty] is {!layout_of} for the type of a value, an
    element or a member, where {!without_size} has found no error. It raises
    [Failure] if [ty] has no layout. *)

val without_size : t -> Ty.t -> (Source.Span.t -> Source.Diagnostic.t) option
(** [without_size st ty] is the error for the use of a [ty] where a type must
    have a size, if it has none: an abstract type of another module or of a
    module type, a C struct whose members are not known, or a struct that needs
    its own members. It is [None] if [ty] has a size.

    It reads the members of what a [ty] holds, if nothing has needed them yet.
    So it has to be asked before {!structs} is used for the members of a type
    that the function did not write itself: that of a parameter, of a variable
    of the module, and of what a pointer or a slice leads to. *)

val enumerators : t -> Ty.enum -> Ty.enumerator list
(** [enumerators st enum] is the enumerators of [enum], in the order written. *)

val value_type : t -> Ast.type_ -> Ty.t
(** [value_type st written] is the type that [written] gives a value: the
    `Point` of a compound literal, or the target of a conversion. It must have a
    size, or that is reported. *)

val result_type : t -> Ast.type_ -> Ty.t
(** [result_type st written] is as [value_type], but can also be `void`, as in a
    cast that drops a value. *)

val variable_types :
  t -> Ast.type_ -> Ast.variable list -> (Ast.variable * Ty.slot) list
(** [variable_types st written variables] is each of [variables] with its type,
    for a declaration that starts with the type [written]. For `int[*] xs` the
    length comes from the initializer. *)

val value_type_either : t -> Ast.type_or_expr -> Ty.t
(** [value_type_either st written] is as [value_type], for what the parser could
    not tell from an expression, such as the `T` of `(T)(x)`. *)

(** {1 Declarations in functions} *)

val bind : t -> Token.t option -> Ty.slot -> Symbol.t option
(** [bind st token slot] gives the parameter or the variable that [token] names
    the type in [slot], and is its symbol. It is [None] if [token] is missing or
    names nothing. *)

val set_constant : t -> Symbol.t -> local_constant -> unit
(** [set_constant st symbol constant] records that [symbol], a `constexpr`
    constant of a function, is now as far as [constant]. *)

val define_type : t -> Symbol.t -> Ast.type_ -> unit
(** [define_type st symbol written] is for a `type` in a function, which gives
    [symbol] the type [written]. *)

(** {1 Reporting} *)

val report : t -> Diagnostic.t -> unit
val report_all : t -> Diagnostic.t list -> unit

val report_at :
  t -> Source.Span.t option -> (Source.Span.t -> Diagnostic.t) -> unit
(** [report_at st span diagnostic] reports [diagnostic span]. Without a span it
    reports nothing, as the parser has reported what is missing. *)

val report_expr : t -> Ast.expr -> (Source.Span.t -> Diagnostic.t) -> unit
(** [report_expr st e diagnostic] is [report_at] with the span of [e]. *)

(** {1 Places in the source} *)

val operator_span : _ Ast.node -> Source.Span.t
(** [operator_span node] is where the operator of an expression or an assignment
    is, such as the `+` of `a + b`. It raises if [node] has none. *)

val closing_brace : _ Ast.node -> Source.Span.t option
(** [closing_brace block] is where the brace at the end of [block] is, or [None]
    if it is missing. *)

val macro_span : Ast.expr_macro -> Source.Span.t
(** [macro_span macro] is where the name of [macro] is. *)

val node_span : _ Ast.node -> Source.Span.t
(** [node_span node] is from the first token of [node] to the last. A node with
    no token is missing from the source, and gets the span of what it is missing
    from. *)

val expr_span : Ast.expr -> Source.Span.t
(** [expr_span e] is [node_span] for an expression. *)

(** {1 Typed expressions} *)

val typed : Source.Span.t -> Typed.expr_kind -> Ty.t -> Typed.expr
(** [typed span kind ty] is the typed expression [kind], of the type [ty]. *)

val invalid : Source.Span.t -> Typed.expr
(** [invalid span] stands for an expression that has been reported. Its type is
    [Error], which agrees with every type, so nothing around it is reported
    because of it. *)

val reject : t -> Ast.expr -> (Source.Span.t -> Diagnostic.t) -> Typed.expr
(** [reject st e diagnostic] reports [diagnostic] with the span of [e], and is
    [invalid] there. It is how most of the checker ends on a mistake:

    {[
    reject st e (fun span -> Errors.not_a_pointer span ty)
    ]} *)

val name_member : t -> Token.t -> Named.member -> unit
(** [name_member st name member] notes that [name], as the `x` of `copy.x`, of
    [{ .x = 1 }] or of `case .x(n):`, stands for [member], for {!found}. *)

val note_unknown_member : t -> Token.t -> base:Ty.t -> unit
(** [note_unknown_member st name ~base] notes that [name], after a `.`, was
    looked for in a [base] and not found, for {!found}. It reports nothing. *)

val note_cast : t -> at:Source.Span.t -> Ty.t -> unit
(** [note_cast st ~at into] notes that the cast whose first `(` is at [at] is
    one to the type [into]: the `int` of `(int)2.5`. The typed tree does not
    have it, as it has only a `2` there. *)

val type_of_cast : t -> at:Source.Span.t -> Ty.t
(** [type_of_cast st ~at] is the type that {!note_cast} noted for the cast whose
    first `(` is at [at]. So the type is not read again, which would check the
    lengths in it again: that of `(int[f((int[1]*?)nullptr)]*?)nullptr` has a
    cast in it too, and each one in another would double the work. It raises
    [Failure] if the cast was not checked. *)

(** {1 The end} *)

val values : local_constant Symbols.t -> Interface.constant Symbols.t
(** [values constants] is those of [constants] that have a value. *)

type found = {
  structs : Ty.structs;
      (** the members of each struct, union and enum union of the interface and
          of every function *)
  diagnostics : Source.Diagnostic.t list;
  locals : Ty.slot Symbols.t;
      (** the type of each parameter, variable and name that a `case` binds, in
          every function, as {!bind} gave it *)
  constants : Interface.constant Symbols.t;
      (** the value of each enumerator and `constexpr` constant that a function
          declares *)
  names : Named.name list;
      (** each name that {!name_member} noted, and the name of each member of a
          body that is written in a function, where it is declared. They are in
          no order: {!Named.of_names} sorts them. *)
  unknown_members : unknown_member list;
      (** each name that {!note_unknown_member} noted, in no order. One in a
          deferred statement is there for where that is written and for each
          exit that runs it. *)
}
(** What the check leaves in [st], beside what its steps return. Both grow with
    each step, so they are read once, when all the steps are done. *)

val kept : t -> kept
(** [kept st] is what the functions that were checked with [st] leave for the
    others. Call it after the last of them. *)

val finish : t -> found
(** [finish st] is what the check with [st] found. Call it after the last step:
    a struct that a later step meets is not in it, and neither is what that step
    reports. *)
