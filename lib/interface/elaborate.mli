(** Turns a type as it is written, a piece of the syntax tree, into a {!Ty.t}.
    To elaborate a type is to do this. It reports the types that make no sense,
    as `int?`, and keeps the bodies of the structs and enums that it has seen in
    the file.

    {1 A type goes from the inside out}

    {v
    const int*[4]         array of 4
                              |
                           pointer
                              |
                            const
                              |
                             int

    int                   { ty = int;             access = none  }
    const                 { ty = int;             access = Const }
    pointer               { ty = const int*;      access = none  }
    array of 4            { ty = const int*[4];   access = none  }
    v}

    Each step gives a [Ty.slot], and not only a [Ty.t], since the next step
    needs the `const`: a pointer takes it into its own type.

    {1 The members of a struct wait}

    {v
    type Node = struct {
        int value;
        Node*? next;
    };
    v}

    The type of `next` is made from `Node`, which is what is being defined. If
    the members were read at once, `Node` would have no type yet, and would be
    reported as defined as itself. So it goes in two steps:

    {v
    definition    Node is Struct id           members: waiting
                       |
                       |  Node is bound to it
                       v
    finish        Node*? is found             members: value, next
    v}

    A call in a type can need the members before [finish], and then
    {!without_size} reads them.

    Between the two, a struct is known only by its id, which is all that a
    pointer to it needs. The enumerators of an enum do not wait: their values
    need no members, only other constants, and those are found on demand.

    {1 How it is used}

    `Interface` makes one [t] for a file, elaborates every declaration, and
    calls [finish] at the end. `Check` has one [t] for the types in function
    bodies, and calls [finish] after each. *)

type t

(** What a constant expression in a type is for, which messages say. *)
type constant_purpose =
  | Length  (** `4` in `int[4]` *)
  | Index
      (** `2` in [int[*] a = { [2] = 7, [0] = 5, 6 };], a designator that gives
          the array its length *)
  | Enumerator  (** `5` in [enum { B = 5 }] *)
  | Width  (** `3` in `unsigned int kind : 3` *)

type evaluated = {
  found : Integer.typed_value option;
      (** [None] when what is wrong was reported *)
  diagnostics : Source.Diagnostic.t list;
}

type constant = constant_purpose -> Ast.expr -> evaluated
(** A function that evaluates a constant expression. [constant purpose e] is the
    value of [e], and what there is to report about it. It knows the names that
    are in scope where [e] is written: for the second value of

    {v
    constexpr int ZERO = 0;
    type Bits = enum { ONE = ZERO + 1, TWO = ONE * 2 };
    v}

    it finds `ZERO` as a constant of the module, and `ONE` as an enumerator that
    [declare] was given while the body is read.

    It is made from [Check.constexpr], which has to be handed in, as `Check`
    depends on this library. *)

(** An enumerator, which [declare] is given twice. *)
type declared =
  | Being_read of {
      token : Token.t;
      value : unit -> Integer.typed_value option;
    }
      (** before any value of its body is evaluated. [value ()] evaluates its
          value if that is not known yet, as an integer, which it is until the
          body ends. It is [None] if the value needs itself, which it reports:

          {v
          type Order = enum { FIRST = SECOND, SECOND };

          error: cycle detected when evaluating `FIRST`
          v} *)
  | Read of { token : Token.t; enum : Ty.enum; value : Z.t }
      (** when its enum is known. As in C it is then a constant of the enum, in
          the scope that the enum is written in. *)

val cycle_in_constant : string -> Source.Span.t -> Source.Diagnostic.t
(** [cycle_in_constant name span] is the error for a constant or an enumerator
    called [name] whose value needs itself, at the [span] of the name that
    declares it:

    {v
    constexpr int A = B + 1;
    constexpr int B = A;

    error: cycle detected when evaluating `A`
    v} *)

type bodies
(** The members of the structs and the enumerators of the enums that are known,
    and those that are still to be read. The types of a file and those in its
    functions share one, as a function can be checked while the types are being
    read, and needs the members of a struct then:

    {v
    int[area(2, 3)] cells = {};                  an int[6]

    constexpr int area(int a, int b) {
        Pair p = { a, b };                       `Pair` is read here
        return p.a * p.b;
    }
    type Pair = struct { int a; int b; };
    v}

    {!Body_progress} says how far each is. {!without_size} reads the members of
    a struct that are needed, and {!finish} reads the rest. *)

val bodies :
  structs:Ty.structs ->
  enums:Ty.enums ->
  nodiscard:Nodiscard_types.t ->
  deprecated_members:Deprecated_members.t ->
  bodies
(** [bodies ~structs ~enums ~nodiscard ~deprecated_members] has those that are
    known from the start, as those of the modules that the file includes. *)

val read_body :
  bodies ->
  Symbol.Body_id.t ->
  (Ty.body option, Source.Span.t -> Source.Diagnostic.t) result
(** [read_body bodies id] is the body of [id]. It reads the members of [id] and
    of all that it holds first, if nobody has needed them yet. It is [Ok None]
    for a struct that a C header only declares, and an [Error] for a struct that
    needs its own members, as {!without_size} gives it. *)

val has_reported_part : bodies -> Ty.t -> bool
(** [has_reported_part bodies ty] is whether something was reported about [ty]
    or about the members of what a value of [ty] holds, such as that it is too
    large. Nothing can be evaluated with such a value. The members that it holds
    must have been read, as {!without_size} does. *)

type enumerator_read =
  | Enumerator_read
  | Enumerator_being_read  (** by what asks for it, as it needs itself *)

val read_enumerator : bodies -> Ty.t -> at:Source.Offset.t -> enumerator_read
(** [read_enumerator bodies ty ~at] reads the enumerator that is written at [at]
    in a struct of [ty], so that [declare] is called with it, and no other
    member of that struct. For the `OPEN` of

    {v
    type Door = struct { enum { SHUT, OPEN } state; int[width()] sizes; };
    constexpr int width() { return (int)OPEN + 1; }
    v}

    only the type of `state` is needed, and so the length of `sizes` can need
    `OPEN`. It does nothing if [ty] has no struct with [at] in it that is still
    to be read. *)

val create :
  Target.t ->
  Symbol.Module_id.t ->
  Symbol.Body_id.place ->
  diagnostics:Source.Diagnostics.t ->
  bodies:bodies ->
  constant:constant ->
  name:(t -> Ast.path -> Ty.slot) ->
  tag:(t -> Ast.ty_tag -> Ast.path -> Ty.slot) ->
  declare:(declared -> unit) ->
  t
(** [create target module_id place ~diagnostics ~bodies ~constant ~name ~tag
     ~declare] is for the types that are written at [place] in [module_id].

    - What is wrong is reported to [diagnostics].
    - [bodies] gets each body that is written or made here.
    - [name t path] gives the type that a path such as `shape::Point` names. It
      has to report a path that names no type, and give an [Error].
    - [tag t node path] does the same for the path in `struct m::name`, a tag of
      a C header.
    - [constant] evaluates the constants in types, as the length of an array.
    - [declare] is called with each enumerator, when its enum begins to be read
      and when it is known. *)

val aside : t -> t
(** [aside t] is for types that are written in the same place as those of [t],
    and that are read while those are not finished, as for a function that is
    checked because the length of an array calls it. {!finish} with one leaves
    what waits in the other alone. They share their bodies. *)

val inside :
  t ->
  Symbol.Owner.t ->
  constant:constant ->
  name:(t -> Ast.path -> Ty.slot) ->
  tag:(t -> Ast.ty_tag -> Ast.path -> Ty.slot) ->
  declare:(declared -> unit) ->
  t
(** [inside t owner ~constant ~name ~tag ~declare] is for the types in a module
    type or a functor of the same file, which see other names. It shares the
    bodies with [t]: what either has seen, the other knows, and [finish] of one
    is [finish] of both.

    A struct or an enum that is written there gets the [owner], where one that
    [t] reads gets [In_file []]. *)

val owner : t -> Symbol.Owner.t
(** [owner t] is what a struct or an enum that [t] reads belongs to: the file,
    or the module type or the functor that [t] is for. *)

val owned_by : t -> Symbol.Owner.t -> t
(** [owned_by t owner] is [t] for the types in the functions of a functor, which
    see the names that [t] sees. A struct or an enum that is written there gets
    the [owner]. It shares the bodies with [t], as [inside] does. *)

(** {1 Types}

    Each function reports what is wrong and gives an [Error] in its place. They
    differ in which types they accept:

    {v
                               void    function    abstract    int[*]
    result                     yes     no          yes         no
    param                      no      no          yes         no
    operand, either            no      no          no          no
    variables                  no      no          no          yes
    definition                 yes     yes         yes         no
    definition_of_abstract     no      no          yes         no
    v}

    A function type is `int(bool)` here. A pointer to one is accepted by all. *)

val result : t -> Ast.type_ -> Ty.t
(** [result t written] is the type of what a function returns. A `restrict` on
    the pointer itself is dropped, as the result is a copy. *)

val param : t -> Ast.param -> Ty.t
(** [param t written] is the type of a parameter, with the `restrict` of the
    pointer itself: `int* restrict` for [int* restrict out]. A caller has to
    keep that promise, but the type of the function has none, so
    [Ty.drop_outer_restrict] takes it away there. Its own `const` is left out,
    as only the body sees it. See {!about_param}.

    It can be an abstract type, as the result can, since an interface may
    declare such a function. Only the module that knows the type can define or
    call it. *)

val operand : t -> Ast.type_ -> Ty.slot
(** [operand t written] is the type that is written in an expression: that of a
    compound literal, as [(Point){ 1, 2 }], or of a cast. It must have a size.
*)

val inferred : t -> Ast.var_decl -> from:Ast.expr -> Ty.t -> Ty.slot
(** [inferred t decl ~from ty] is the place of a variable that [decl] declares
    with `auto`. [ty] is the type of its initializer [from], and the qualifiers
    beside the `auto` are added to it: after `const auto x = 1;`, `x` is a
    `const int`. *)

type about_param = { qualifiers : Ty.qualifiers; alignment : Ty.alignment }

val nothing_about_param : about_param
(** [nothing_about_param] is that of `int n`. *)

val about_param : named:(Ast.path -> about_param) -> Ast.type_ -> about_param
(** [about_param ~named written] is what the type of a parameter says about the
    parameter itself, which only the body of the function has to respect:

    {v
    const int n           const
    const int* p          nothing, as it is about what p points to
    int* const p          const
    const int[4] a        const
    virtio::desc_t d      the alignment that the typedef gives
    v}

    [named path] is what comes with a type of that name, as a typedef of a C
    header can have both. *)

val variables :
  t -> Ast.type_ -> Ast.variable list -> (Ast.variable * Ty.slot) list
(** [variables t written variables] is each of [variables] with its place. They
    share the type [written], which is elaborated once, so that
    [struct { int x; } a, b;] gives both one type.

    The initializer gives `T[*]` its length, which is one more than the largest
    index in it. After [int[*] a = { [2] = 7, [0] = 5, 6 };], `a` is an
    `int[3]`. *)

val either : t -> Ast.type_or_expr -> Ty.slot
(** [either t written] is the type that [written] is if it is read as one. It is
    for a place where the parser cannot tell a type from an expression, as the
    `T` in `(T)(x)`, which can be a cast or a call. It must have a size, as for
    [operand]. *)

val definition : t -> name:string -> Ast.type_ -> Ty.slot
(** [definition t ~name written] is what [name] stands for, where a `type` gives
    it to [written]. If [written] is itself the body of a struct or an enum, the
    body gets this [name] for messages. *)

val definition_of_abstract : t -> name:string -> Ast.type_ -> Ty.slot
(** [definition_of_abstract t ~name written] is [definition], for a [name] that
    was declared as `type name;` before: in the interface, or in the module type
    that a `S<N = T>` refines. It must not be `void` or the type of a function,
    as a function can take a value of the abstract type. *)

val incomplete : t -> Ty.t -> (Source.Span.t -> Source.Diagnostic.t) option
(** [incomplete t ty] is the error to give where [ty] needs a size and has none:
    an abstract type, or a struct that a C header only declares. It is [None] if
    [ty] has a size.

    {v error: the size of `Stack` is not known v}

    The note in it says who knows the size. That depends on the
    {!Symbol.Owner.t} of the abstract type:

    {v
    type Stack;  in stack.clmi        only `stack.clm` knows its definition
    type Key;    in a module type     the module type does not say what it is
    v}

    It is also [None] for a struct whose members are still waiting. That has a
    size, though nobody knows it yet. See {!without_size}. *)

val without_size : t -> Ty.t -> (Source.Span.t -> Source.Diagnostic.t) option
(** [without_size t ty] is {!incomplete}, where the members of what [ty] holds
    are needed now, as for a variable. It reads them if nobody has. So it also
    gives an error for a struct that needs its own members:

    {v
    type Buf = struct { int[size()] cells; };
    constexpr int size() {
        Buf b = {};
        return 1;
    }

    error: cycle detected when computing the members of `Buf`
    v}

    The type `Buf*` needs no members, and there is no error for it. *)

(** {1 Bodies} *)

(** The file that has to report a type of an instance that is too large. *)
type checked_in =
  | This_file
  | Another_file
      (** that of the application that makes the instance, where it is found
          when that file is compiled *)

val instantiate :
  ?sizes:checked_in ->
  t ->
  Symbol.Body_id.t ->
  of_:Symbol.Body_id.t ->
  used_at:Source.Span.t ->
  Ty.substitution ->
  unit
(** [instantiate ?sizes t id ~of_ ~used_at substitution] makes the struct,
    union, enum or enum union [id] an instance of [of_]: it has the same
    members, with the [substitution] applied to the type of each. For
    [Ord<Key = int>] it turns [Key*] into [int*].

    The [substitution] is not used before [finish], when the members of [of_]
    are known. What is wrong with a member then, such as a type that is too
    large, is reported at [used_at]. The size is not looked at if [sizes] is
    [Another_file]; it is [This_file] if it is left out. Only the first call for
    an [id] counts, or the first with [This_file] if there is one. *)

val check_instantiated :
  t -> Ty.substitution -> used_at:Source.Span.t -> Ty.t -> unit
(** [check_instantiated t substitution ~used_at ty] has [finish] look at the
    size of each array that [substitution] makes of those in [ty]. That is for
    the type of a function or a variable, or for what a `type` stands for. The
    members of an instance are looked at anyway.

    {v
    module many(elem : Any) {
        int count(elem::Key[2000000000]* keys);
    }
    module large = many(bytes);
    v}

    Here [ty] is the type of `count` in `many`, and [used_at] is `many(bytes)`.
    The error is there if a `bytes::Key` is too large for the array. *)

val finish : t -> unit
(** [finish t] reads the members of every body seen since the last time, if
    nothing has needed them before, and makes the instances that were asked for.

    When the members of a body are read, by this or before, it is also reported
    what can be found only then: a struct with itself in it by value, and a body
    of 2^60 bytes or more. [finish] reports an array of that size, unless its
    elements are still being read, as in a function that the length of a member
    calls. Then the last [finish] of the file does. *)

val nodiscard : bodies -> Nodiscard_types.t
(** [nodiscard bodies] is which of the types that [bodies] knows are
    `nodiscard`: those that it was made with, those that {!add_nodiscard} added,
    and the instances of any of them. *)

val deprecated_members : bodies -> Deprecated_members.t
(** [deprecated_members bodies] is which members of the bodies that [bodies]
    knows are `deprecated`. Those of a body are there once its members are read.
*)

val add_nodiscard : bodies -> Ty.t -> Attributes.mark -> unit
(** [add_nodiscard bodies ty mark] notes that [ty] is `nodiscard`. *)

val known_bodies : t -> bodies
(** [known_bodies t] is what [t] was made with. *)

val wait_for_given :
  t ->
  Ty.structs ->
  real:(cyclic:(Symbol.t -> Ty.slot) -> Ty.substitution) ->
  unit
(** [wait_for_given t structs ~real] is for bodies that [t] was given and that
    are not written here, as those of the module's own interface. Their members
    get the substitution [real ~cyclic] when they are read:

    {v
    lib.clmi    type Key;
                type Node = struct { Key* key; };
    lib.clm     type Key = int;                      Node has an `int* key`
    v}

    [cyclic] is for an abstract type whose definition is being read. The body
    cannot be read then, which {!without_size} reports. *)

val structs : t -> Ty.structs
(** [structs t] is every body whose members were read, with those given to
    [create]. One that nothing has needed since the last [finish] is not in it.
*)

val layout_of : t -> Ty.t -> Layout.t option
(** [layout_of t ty] is the layout of [ty], or [None] if [ty] is {!incomplete},
    as a C struct with a member that is not implemented. The members of any
    other struct in it were read, as {!without_size} does. The layout of a
    struct is worked out once, for all the calls. *)

val enums : t -> Ty.enums
(** [enums t] is the enumerators of every enum that is known. They are there as
    soon as the enum is read. *)

val is_assignable : t -> Ty.slot -> bool
(** [is_assignable t slot] is [Value_facts.is_assignable] for the bodies of [t].
    As for the two below, each body is gone through once for all the uses of [t]
    and of the others that share its {!bodies}, and {!without_size} must have
    given [None] for the type. *)

val has_zero : t -> Ty.t -> bool
(** [has_zero t ty] is [Value_facts.has_zero] for the bodies of [t]. *)

val has_size_zero : t -> Ty.t -> bool
(** [has_size_zero t ty] is [Value_facts.has_size_zero] for the bodies of [t].
*)

val member_declarations : t -> Named.name list
(** [member_declarations t] is the name of each member and case in the bodies
    that [t] has read since {!create}, where it declares the member: the `x` of
    [type Point = struct { int x; int y; };] for the member 0 of that body. The
    bodies given to {!create}, and those of instances, are not in it. *)
