(** The types of Clam, as values that the compiler can compare, print and take
    apart. `Interface.Elaborate` makes them from what is written, and every
    phase after it uses them.

    {1 What is written, and its value}

    {v
    int                Integer int
    bool               Bool
    int*               Pointer { pointee = Integer int }
    const int*         Pointer { pointee = Integer int; access = Const }
    int*?              Optional (Pointer { pointee = Integer int })
    int[4]             Array { element = Integer int; length = 4 }
    int[2][3]          Array { element = the Array of int[3]; length = 2 }
    int[]              Slice { element = Integer int }
    const char[]       Slice { element = Integer char; access = Const }
    int(int, bool)*    Pointer { pointee = Function { params = int, bool;
                                                      result = int } }
    Point              Struct id, for a struct of this module or another
    stack::Stack       Abstract symbol, if stack.clmi only has: type Stack;
    v}

    A field that is not shown says that there is no qualifier.

    A name is not a part of a type. After `type Pixel = Point;` and `type Row =
    int[4];`, `Pixel` is the [Struct] that `Point` is, and `Row` is an [Array].

    {1 The two places of a const}

    `const` can be about a place, or about what a pointer in that place points
    to. A type has only the second. The first is beside the type, in a {!slot}:

    {v
    const int* const p
        |        |
        |        +---- the place p:        p = q;   is an error
        +------------- what p points to:   *p = 1;  is an error

    slot
    +-----------------------------------+
    | access = Const     <- of p        |
    | ty = Pointer                      |
    |   +-----------------------------+ |
    |   | access = Const   <- of *p   | |
    |   | pointee = Integer int       | |
    |   +-----------------------------+ |
    +-----------------------------------+
    v}

    So a copy of `p` has the type `const int*`: the `const` of `p` stays behind,
    and the one of what it points to goes along. The two meet at `&`, where the
    access to a place becomes that of a pointer ({!pointer_to}), and at `*`,
    where it goes back ({!val-pointee}).

    `volatile` is in the same two places as `const`, and both are in an
    [access]. Beside each access is an [alignment], for what a typedef of a C
    header says about a place. A message writes it as `alignas(16)`. `restrict`
    is only about a pointer, so it is a part of the pointer's type, the
    [aliasing]. *)

module Body_id = Symbol.Body_id

include module type of struct
  include Qualifier
end

(** {1 The types} *)

(** The type of a value. *)
type t =
  | Integer of Integer.t  (** `int`, `unsigned char`, `size_t` *)
  | Floating of Floating.t  (** `float`, `double`, `long double` *)
  | Bool
  | Void  (** a result, what a `void*` points to, or a case with no payload *)
  | Pointer of pointer
      (** `T*`, which is never null. One to [Void] is `void*`, C's untyped
          pointer. *)
  | Optional of t
      (** `T*?`, a pointer that may be null. What is inside is a [Pointer]. *)
  | Nullptr  (** the type of `nullptr` *)
  | Struct of Body_id.t
      (** The members are in a {!structs}, and not here, so that a struct can
          have a pointer to itself. *)
  | Union of Body_id.t  (** `union`: untagged, as C's are *)
  | Enum_union of Body_id.t
      (** `enum union`: one of several cases, with a tag that says which *)
  | Abstract of Symbol.t
      (** What `type Stack;` in `stack.clmi` is to other modules, or in a module
          type to anyone. Its size is not known, and it is equal to no other
          type. The symbol is that of `Stack`. *)
  | Array of { element : t; length : int }
      (** `T[4]`. Its elements have the access of the slot that it is in: with
          `const int[4] a`, the slot of `a` is [Const], and so is that of
          `a[0]`. *)
  | Slice of slice
      (** `T[]`: a pointer to the first element, and how many there are *)
  | Function of signature
      (** `int(bool)`, which is not the type of any value: what a pointer to a
          function points to *)
  | Enum of enum  (** the value of one of its enumerators *)
  | Error
      (** What was wrong and has been reported. It agrees with every type, so
          that one mistake gives one message. *)

and pointer = {
  pointee : t;
  access : access;  (** to what it points to, through it *)
  alignment : alignment;  (** of what it points to, as far as it promises *)
  aliasing : aliasing;
}

and slice = { element : t; access : access; alignment : alignment }

and slot = private { ty : t; access : access; alignment : alignment }
(** A place: a variable, a member or an element. It is the type of what the
    place holds, and the access to the place itself. For `int* const p` these
    are `int*` and [Const].

    As in C, the access to an array is that to its elements too, so `int[4]` is
    never in a slot whose elements have another access. The alignment is that of
    the whole array: see {!Layout.element} for that of an element. *)

and signature = {
  params : t iarray;
      (** with a `restrict` on a parameter itself, which is a part of the type
          of the function: `int first(int* restrict p);` has another type than
          `int second(int* p);`. A `const` or `volatile` there is not, as only
          the body sees it. *)
  result : t;  (** without a qualifier on the result itself *)
  is_variadic : bool;  (** declared with `...`, which only a C function is *)
}

and enum = {
  id : Body_id.t;
  underlying : Integer.t;
      (** `unsigned char` in `enum : unsigned char`, or the type that C gives an
          enum with no type written, most often `int` *)
  in_bits : Integer.t;
      (** The type that a bit-field of it is laid out as. It is unsigned where
          no type is written and no enumerator is negative, as C compilers have
          it, though [underlying] is `int`. *)
}

(** {1 Members and enumerators}

    A [t] says only which struct it is. What is in it is in a map beside the
    types:

    {v
    type Reading = struct {
        const char[] name;        name = name     slot = const char[]
        unsigned int kind : 3;    name = kind     bits = 3 of unsigned int
        int : 0;                  no name         bits = 0, only padding
        union {                   no name         slot = the union, anonymous
            int whole;
            float part;
        };
    };
    v}

    The index of a member is its place in this list, with the padding counted.
*)

type bits = {
  width : int;
      (** 0 only for padding, after which the next bit-field starts a new unit
      *)
  laid_out_as : t;
      (** the type that it is declared with in C: an integer type or `bool`. For
          an enum it is the [in_bits], which can be unsigned where the enum is
          an `int`. *)
}
(** What a member that is a bit-field has besides its type. For `unsigned int a
    : 3` the width is 3. *)

type member = {
  name : string option;
  slot : slot;
  bits : bits option;
  is_unaligned : bool;
      (** whether it can be at an address that its type does not allow, as in a
          packed struct *)
}
(** A member of a struct or a union, or a case of an enum union. One with no
    name is an anonymous struct or union, or a bit-field that is only padding.
*)

type members = {
  members : member iarray;
  layout : C_include.layout option;
      (** what C says about a type from a C header, which can have a `#pragma
          pack` or attributes. One of Clam has none, and {!Layout} works it out.
      *)
}

type body =
  | Members of members  (** of a struct *)
  | Alternatives of members  (** of a union *)
  | Cases of { tag : Integer.t; cases : member iarray }
      (** of an enum union. The type of one with no payload is [Void]. *)

type structs = body Body_id.Map.t
(** The body of each struct, union and enum union. In a body the members are in
    the order they are written, which is what the index of a member counts. *)

type enumerator = { name : string; value : Z.t }

type enums = enumerator list Body_id.Map.t
(** The enumerators of each enum, in the order they are written. For
    [enum { A, B = 5, C }] they are `A` with 0, `B` with 5 and `C` with 6. *)

val members_of : body -> member iarray
(** [members_of body] is the members of a struct or a union, or the cases of an
    enum union. Padding is among them. *)

val with_members : member iarray -> body -> body
(** [with_members members body] is [body] with [members] in the place of
    [members_of body]. The layout or the tag stays. *)

val all_members : structs -> Body_id.t -> member iarray
(** [all_members structs id] is the members or the cases of [id], with the
    padding. It raises if [structs] does not have [id], as for a C struct that
    is only declared (`struct opaque;`). *)

val member_at : structs -> Body_id.t -> int -> member option
(** [member_at structs id index] is the member at [index] in
    [all_members structs id], or [None] if there are fewer members. It raises
    where [all_members] does. *)

val is_padding : member -> bool
(** [is_padding member] is whether [member] is a bit-field with no name, as in
    [struct { int a : 3; int : 5; }], which has no value. *)

val members : structs -> Body_id.t -> (int * member) list
(** [members structs id] is those of [all_members structs id] that are not
    padding, each with its index there. For `Reading` above the indexes are 0, 1
    and 3. It raises where [all_members] does. *)

type named_member = {
  index : int;  (** its index in [body_id], as in {!all_members} *)
  member : member;
  body_id : Body_id.t;  (** the struct or union that it is declared in *)
  outer : (int * member) list;
      (** the anonymous members that it is in, the innermost first, each with
          its index *)
}
(** A member that `.` finds by its name. *)

val find_member : structs -> Body_id.t -> string -> named_member option
(** [find_member structs id name] is the member [name] of the struct or union
    [id], or of an anonymous one in it, or the case [name] of an enum union. For
    `part` of `Reading` above, the [outer] is the union, at index 3. It raises
    where [all_members] does. *)

val member_names : structs -> Body_id.t -> string list
(** [member_names structs id] is each name that {!find_member} finds in [id], in
    the order that they are declared: `name`, `kind`, `whole` and `part` for
    `Reading` above. A name that is declared twice, which is an error, is there
    twice. It raises where [all_members] does. *)

val through_pointers : t -> t
(** [through_pointers t] is where `.` looks for a member of a [t]: for a
    `Point**` it is `Point`. It does not go through an [Optional]: a `Point*?*`
    gives the `Point*?`. *)

val has_any_alignment : t -> bool
(** [has_any_alignment t] is whether a value of type [t] can be at every
    address: a `bool`, an integer of 8 bits, or an array of these. A member of a
    packed struct can be pointed to only if its type is one of them. *)

(** {1 Places} *)

val mutable_ : t -> slot
(** [mutable_ t] is a place that holds a [t] and has no qualifier, as `x` in
    `int x`. It is also what a [t] that is in no place becomes where a [slot] is
    asked for. *)

val aligned : alignment -> slot -> slot
(** [aligned alignment slot] is [slot] with [alignment] in the place of its own.
*)

val drop_outer_restrict : t -> t
(** [drop_outer_restrict t] is the type of what is read from a place that holds
    a [t]. As in C, a copy of a `restrict` pointer is not `restrict`:

    {v
    int* restrict         int*
    int* restrict[2]      int*[2]
    int* restrict*        int* restrict*     only behind the copied pointer
    v} *)

val with_outer_aliasing : aliasing -> t -> t
(** [with_outer_aliasing aliasing t] is [t] with [aliasing] on the pointer that
    it is itself, or on each element if it is an array of pointers:

    {v
    Restrict    int*             int* restrict
    Restrict    int*[2]          int* restrict[2]
    May_alias   int* restrict    int*
    Restrict    int              int, as it is no pointer
    v} *)

val aliasing : t -> aliasing
(** [aliasing t] is [Restrict] if [t] is itself a `restrict` pointer, or an
    array of them: `int* restrict`, `int*? restrict` or `int* restrict[2]`. It
    is [May_alias] for `int* restrict*`, whose `restrict` is behind the pointer.
*)

val pointer_to : slot -> t
(** [pointer_to slot] is the type of the address of a place like [slot]. The
    access to the place becomes that of the pointer:

    {v
    the place x         the type of &x
    ----------------    ----------------
    int x               int*
    const int x         const int*
    int* const x        int* const*
    const int[4] x      const int[4]*
    v} *)

val slice_of : slot -> t
(** [slice_of slot] is the type of a slice whose elements are places like
    [slot]. For `const int` it is `const int[]`. *)

val pointee : pointer -> slot
(** [pointee pointer] is the place that [pointer] leads to, as it is seen
    through it. For a `const int*` it holds an `int` and is [Const], also if the
    variable that it points to can be assigned to by its name. *)

val element : slice -> slot
(** [element slice] is the place of one element, as it is seen through [slice].
    For a `const char[]` it holds a `char` and is [Const]. *)

val qualify : qualifiers -> slot -> slot
(** [qualify qualifiers slot] is [slot] with [qualifiers] added. None is taken
    away. `const` and `volatile` go on the place, and `restrict` on the pointer
    in it, or on each one in an array:

    {v
    slot          qualifiers        result
    int           const             const int
    int*          const restrict    int* const restrict
    const int*    const             const int* const
    v} *)

val qualifiers : slot -> qualifiers
(** [qualifiers slot] is what is written about the place and the pointer in it.
    For `const int* restrict p` it is only `restrict`, as the `const` is about
    what `p` points to. *)

val inside : access -> slot -> slot
(** [inside access slot] is [slot] as a part of something with this [access]. It
    is how a `const` gets to a member:

    {v
    type Size = struct { int width; };

    void f(const Size size) {
        size.width = 1;     // the member is an int, inside a const place
    }
    v}

    So the place `size.width` is a `const int`, and the assignment is an error.
*)

val array : slot -> int -> slot
(** [array slot length] is a place that holds [length] elements like [slot]. The
    access goes from the element to the array: an array of 4 `const int` is a
    [Const] place that holds an [int[4]]. *)

(** {1 Putting types in the place of others}

    A module type has types in it that a use of it fills in:

    {v
    module type Ord {
        type Key;
        type Pair = struct { Key* first; Key* second; };
        int compare(Pair* pair);
    }
    module type Ints = Ord<Key = int>;
    v}

    `Interface` makes the types of `Ints` from those of `Ord`. The
    [substitution] has [int] for `Key`, and for the body of `Pair` a new one:

    {v
    in Ord                                     in Ints
    Key*                                       int*
    Pair of Ord          substitute        Pair of Ints
    struct { Key* first;     ----------->      struct { int* first;
             Key* second; }                             int* second; }
    v} *)

val body_id : t -> Body_id.t option
(** [body_id ty] is which struct, union, enum or enum union [ty] is, or [None]
    for any other type. *)

val mentions_error : t -> bool
(** [mentions_error ty] is whether there is an [Error] anywhere in [ty] as it is
    written, as in `int(Missing)*`. It does not look at members. *)

val find_body : (Body_id.t -> bool) -> t -> t option
(** [find_body satisfies ty] is the first struct, union, enum or enum union in
    [ty] as it is written whose body [satisfies], or [None]: `Point` for the
    body of `Point` and `int(Point*[4])`. It does not look at members. *)

type substitution = {
  whole : t -> slot option;
      (** what to put for a type with all that is in it. It is asked of each
          type before its parts are looked at, and of these if it is [None]. *)
  abstract : Symbol.t -> slot;  (** what to put for an abstract type *)
  body : Body_id.t -> Body_id.t;
      (** which struct, union, enum or enum union to put for one *)
}
(** What to put in the place of the abstract types and the bodies in a type. For
    one that stays as it is, [body] returns the same id, and [abstract] a place
    that holds the same [Abstract]. Most substitutions have {!by_parts} for
    [whole]. *)

val by_parts : t -> slot option
(** [by_parts ty] is [None]: no type is replaced as a whole. *)

val substitute : substitution -> slot -> slot
(** [substitute substitution slot] is [slot] with [substitution] applied to
    every part of its type:

    {v
    abstract gives int for Key         abstract gives int* for Key
    Key*[4]       int*[4]              const Key*       int* const*
    v}

    On the right, the `const` stays about the `Key` that is pointed to, which is
    now a pointer. It is not on the `int`, as it would be if the text were
    replaced.

    The members of a struct are not a part of its type, so they are not looked
    at: see {!substitute_body}. *)

val substitute_signature : substitution -> signature -> signature
(** [substitute_signature substitution signature] is [signature] with
    [substitution] applied to each parameter and to the result. A `restrict` on
    a parameter itself stays, and one on the result goes. *)

val substitute_body : substitution -> body -> body
(** [substitute_body substitution body] is [body] with [substitution] applied to
    the type of each member. *)

(** {1 Comparing two types}

    There are three questions, from the strictest to the loosest:

    {v
    agrees           are they one type?
    coerces          is a value of one accepted where the other is asked for?
    is_arithmetic    (of both) is a number converted to another type of numbers?
    v} *)

val agrees : t -> t -> bool
(** [agrees a b] is whether [a] and [b] are one type:

    {v
    a                b                agrees a b
    int              int              true
    long             long long        false, also where both have 64 bits
    int*             const int*       false
    Point            Size             false, also with the same members
    [Error]          anything         true
    v} *)

val slots_agree : slot -> slot -> bool
(** [slots_agree a b] is whether [a] and [b] hold one type with one access. For
    `int x` and `const int y` it is false. A slot that holds an [Error] agrees
    with every other. *)

val equal_slots : slot -> slot -> bool
(** [equal_slots a b] is [slots_agree a b], but an [Error] is the same type as
    another [Error] only. It is for sorting out which types there are, where one
    that is not known must not stand for an `int` and a `long` too. *)

val equal_signatures : signature -> signature -> bool
(** [equal_signatures a b] is whether [a] and [b] take and return the same
    types, in the way of {!equal_slots}. *)

val slots_agree_with :
  same_body:(Body_id.t -> Body_id.t -> bool) -> slot -> slot -> bool
(** The same, with another idea of which structs, unions and enums are the same.
    It is asked of two of one kind. *)

val signatures_agree_with :
  same_body:(Body_id.t -> Body_id.t -> bool) -> signature -> signature -> bool

val slots_can_agree :
  same_body:(Body_id.t -> Body_id.t -> bool) -> slot -> slot -> bool
(** [slots_can_agree ~same_body a b] is whether [a] and [b] can be one type in
    the whole program, as far as one module knows. An abstract type can be any
    type, as only its own module knows its definition:

    {v
    a               b               agree     can agree
    lib::Handle*    int*            false     true, if Handle is an int
    lib::Handle*    long            false     false
    v}

    [same_body] is as for {!slots_agree_with}. *)

val signatures_can_agree :
  same_body:(Body_id.t -> Body_id.t -> bool) -> signature -> signature -> bool
(** [signatures_can_agree ~same_body a b] is whether [a] and [b] can take and
    return the same types, in the way of {!slots_can_agree}. *)

val coerces : from:slot -> into:t -> bool
(** [coerces ~from ~into] is whether a value from the place [from] is accepted
    as an [into] with no cast. It is false where the types agree, as nothing has
    to be converted there.

    {v
    from               into               coerces ~from ~into
    ----------------   ----------------   ------------------------------
    int*               const int*         true
    const int*         int*               false: it would lose the const
    int**              const int**        false: the const is too deep, as in C
    int**              int* const*        true
    int*               int*?              true
    int*?              int*               false: it may be null
    nullptr            int*?              true
    int*               void*              true
    int()*             void*              false: void* is for objects
    int[4]             int[]              true
    const int[4]       int[]              false: it would lose the const
    int*               int*               false: they agree
    int                long               false: see is_arithmetic
    v}

    [from] is a place because of an array: a slice of it points to the elements
    in that place, so their `const` matters. For another value it is copied, and
    the qualifiers of the place do not count.

    The first step is {!is_subtype}, where [from] needs no change. The others
    are for the outermost pointer or value only, as in C. So a pointer to a
    function converts as its type is a subtype, and a `const` inside is an
    error:

    {v
    from                       into                        coerces
    ------------------------   -------------------------   ----------------
    int(int*?, int)*           int(int*, int)*             true
    int(const int*, int)*      int(int*, int)*             false: two types in C
    v} *)

val is_subtype : t -> t -> bool
(** [is_subtype sub super] is whether every value of [sub] can be used as a
    [super] with no change, also to C. Three things are in a type of Clam and
    not in the one of C, and the type that promises more is the subtype:

    {v
    sub                    super              what [sub] promises
    ---------------------  -----------------  --------------------------------
    int*                   int*?              it is not null
    int* restrict          int*               it is the only way to the `int`
    alignas(16) int*       int*               the address is a multiple of 16
    v}

    One rule takes them through a function type: the results go the same way,
    and the parameters the other way round, as a caller is who gives them. So a
    function is a subtype if it needs less of its caller and promises more about
    its result:

    {v
    sub                 super                is_subtype
    int(int*?)*         int(int* )*          true
    int(int* )*         int(int*?)*          false
    int(int* )*         int(int* restrict)*  true
    int*()*             int*?()*             true
    int(int(int* )* )*  int(int(int*?)* )*   true: twice around
    int(int(int*?)* )*  int(int(int* )* )*   false
    int(int*?)**        int(int* )**         false: see below
    int*[2]             int*?[2]             false
    int*                const int*           false: see {!coerces}
    v}

    What a second pointer points to must be the same, as something of [super]
    could be stored there and then read as a [sub].

    `const`, `void*`, slices and arrays are not in the relation, as C has other
    types for them. A call of an `int(const int* )` through an `int(int* )*` is
    undefined there, and each type of slice is a struct of its own, also one
    that differs only in the alignment of its elements.

    A type is a subtype of itself, and of each type that it {!agrees} with. Two
    that are subtypes of each other agree. *)

val is_subtype_with :
  same_body:(Body_id.t -> Body_id.t -> bool) -> t -> t -> bool
(** [is_subtype_with ~same_body sub super] is {!is_subtype}, with another idea
    of which structs, unions and enums are the same. [same_body] is asked of two
    of one kind, the one in [sub] first. *)

val first_dropped_restrict : from:t -> into:t -> int option
(** [first_dropped_restrict ~from ~into] is the position, counted from 1, of the
    first parameter that is `restrict` itself in the function that [from] points
    to and not in the one that [into] points to. It is [None] if there is no
    such parameter, or if either is not a pointer to a function:

    {v
    from                             into                             first_dropped_restrict
    int(int* restrict, int* p, int)*   int(int* q, int* p, int)*      Some 1
    int(int* q, int* restrict, int)*?  int(int* q, int* p, int)*?     Some 2
    int(int* q, int)*                  int(int* restrict, int)*       None: it adds one
    int(int* restrict, int)**          int(int* q, int)**             None: not a pointer to a function
    v}

    Only the parameters of both are compared, as far as the shorter list goes,
    and nothing else of the two types. *)

val is_arithmetic : t -> bool
(** [is_arithmetic t] is whether [t] is a type of numbers or `bool`. A value of
    one converts to any other with no cast, which {!coerces} does not say. *)

val promoted : t -> t
(** [promoted t] is what C's integer promotions make of [t]: `int` for `bool`,
    `char` and `short`. A type that is not an integer or `bool` stays as it is.
*)

val common : t -> t -> t
(** [common a b] is the type that `+` and the like are computed in, for operands
    of the types [a] and [b]. It is C's usual arithmetic conversions, and both
    must be [promoted] first:

    {v
    a                b                common a b
    int              int              int            as for char + short
    unsigned int     int              unsigned int
    long long        long             long long
    long             float            float
    v}

    It raises for what is not a number. *)

val reconcile : t -> t -> t
(** [reconcile a b] is what two types that should be one stand for: [a] if they
    agree, and [Error] if not. The caller has reported the difference, and the
    [Error] keeps later uses from being reported for it again. *)

val reconcile_slots : slot -> slot -> slot
(** [reconcile_slots a b] is [a] if [a] and [b] agree as {!slots_agree} has it,
    and a place that holds an [Error] if not. *)

(** {1 What is inside a type} *)

val bodies_held : t -> Body_id.t list
(** [bodies_held t] is each struct, union and enum union that a value of type
    [t] has whole in it, without those in the members of these: `Point` for
    `Point[4]`, and none for `Point*`. *)

val bodies_needed_first : t -> Body_id.t list
(** [bodies_needed_first t] is each struct, union and enum union whose members C
    has to know to declare something of type [t]. It is those of {!bodies_held},
    and those that an array behind a pointer has:

    {v
    type Node = struct { int value; Node[3]* next; };   next needs the size of a Node
    type Node = struct { int value; Node[] next; };     next is a Node* and a length
    v} *)

val holds_by_value : structs -> Body_id.t -> t -> bool
(** [holds_by_value structs id t] is whether a value of type [t] has a whole
    [id] somewhere in it. It finds a type with no end:

    {v
    type Node = struct { int value; Node next; };       next holds a Node
    type Node = struct { int value; Node*? next; };     next only points to one
    v}

    A struct that [structs] does not have yet counts as empty. *)

val member_without_zero :
  structs -> has_zero:(t -> bool) -> Body_id.t -> member option
(** [member_without_zero structs ~has_zero id] is the first member that keeps
    the struct or union [id] from having a zero, for the message, or [None] if
    it has one. [has_zero] is [Value_facts.has_zero]. If that member is an
    anonymous struct or union, it is the one inside that is to blame. *)

(** {1 Questions about one type} *)

val is_error : t -> bool
(** [is_error t] is whether [t] is an [Error], or an array of them. *)

val forgets_null : from:t -> into:t -> bool
(** [forgets_null ~from ~into] is whether a pointer that may be null in [from]
    is in a place of [into] where it must not be. A mismatch then gets the help
    that is about null.

    {v
    from          into
    int*?         int*         true
    int*?*        int**        true
    int*?[]       int*[]       true
    int*          int*?        false
    v}

    The parameters and the result of a function are not compared, and neither is
    anything but the null. *)

val points_to_function : t -> bool
(** [points_to_function t] is whether [t] is a pointer to a function, as
    `int(bool)*`, or an optional one. *)

val can_be_restrict : t -> bool
(** [can_be_restrict t] is whether `restrict` can be written on a [t]: a pointer
    to an object, one that may be null, or an array of them. A pointer to a
    function cannot have it. It is true for an [Error]. *)

val abstract : t -> Symbol.t option
(** [abstract t] is the symbol of the abstract type that [t] is, or [None] if it
    is another type. A pointer to an abstract type is another type. *)

val has_unknown_params : signature -> bool
(** [has_unknown_params signature] is whether the type of a parameter was
    reported, as in `f(void)`. How many arguments the function takes is not
    known then, so a call is not checked for it. *)

val signatures_agree : signature -> signature -> bool
(** [signatures_agree a b] is whether [a] and [b] take and return the same
    types. It is true if either [has_unknown_params]. *)

(** {1 Writing a type} *)

val pp : Format.formatter -> t -> unit
(** [pp ppf t] writes [t] as it is written in Clam, as [const int*[4]]. An
    [Error] in it is `_`, as rustc writes a type that it does not know:

    {v
    int f(Nope a, int b) { return 1; }       error: cannot find `Nope`
    int main() { return f; }                 found `int(_, int)*`
    v} *)

val pp_slot : Format.formatter -> slot -> unit
(** [pp_slot ppf slot] writes the type and the qualifiers of the place, as
    [int* const]. *)

val pp_qualified : Format.formatter -> slot -> unit
(** [pp_qualified ppf slot] is [pp_slot], with the module that each struct and
    each abstract type is from, as [shape::Point*]. For one of a module that is
    in the file `main` and was given a module type, it has both:
    [main::s::Point*]. Two modules of one name have some of their paths too, as
    [Symbol.Named_file.distinguishing_names] writes them. A struct of a C header
    that has no tag has the header, as `<item.h>::Item*`
    ({!Symbol.Body_id.file}). A type of a parameter has no file, as the body of
    the functor writes [elem::Key]. *)

val distinguishing_texts : slot -> slot -> string * string
(** [distinguishing_texts a b] is [a] and [b] as {!pp_slot} writes them, for a
    message about both. A name that stands for two types in them has its module,
    as {!pp_qualified} writes it, and any other name has not:

    {v
    a             b                      the texts
    one::Node*    two::Node*?            one::Node*    two::Node*?
    one::Node*    int(two::Node, Key)*   one::Node*    int(two::Node, Key)*
    one::Node*    one::Node*?            Node*         Node*?
    Node* of a/node.clm, Node*? of b/node.clm
                                         a/node::Node* b/node::Node*?
    elem::Key* of `store`, elem::Key* of `view`
                                         store::elem::Key*  view::elem::Key*
    v}

    The first two columns say which types they are. In the last line, two
    functors have a parameter of one name.

    A module that is written in a file can have two types of one path: the
    `Item` of its body, and the `stack::Item` that its module type shows. Then
    the one of the body stays short:

    {v
    module stack : Stack {
        type Item = struct { int value; };
        int value(Item* item) { return item.value; }
        int again(Item* item) { return stack::value(item); }
    }                                                         main::stack::Item*
                                                              Item*
    v} *)

val pp_signature : Format.formatter -> signature -> unit
(** [pp_signature ppf signature] writes a function type: [int(int, bool)]. *)
