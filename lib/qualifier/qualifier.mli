(** `const`, `volatile` and `restrict`: what C's qualifiers say, and about what.

    {1 What a qualifier is about}

    One written before the `*` is about what the pointer points to. One written
    after it is about the variable that holds the pointer, except for
    `restrict`, which is about the pointer:

    {v
    void show(const int * const restrict p)
              ^^^^^       ^^^^^ ^^^^^^^^
                |           |      |
                |           |      the pointer: p is the only way to
                |           |      reach what it points to
                |           p itself: `p = nullptr` is an error
                what p points to: `*p = 1` is an error
    v}

    The parts are kept where they belong. An {!access} is with each place that
    can be read or written, and an {!aliasing} is a part of the pointer type:

    {v
    declaration          p itself     what it points to     the pointer
    int* p               Mutable      Mutable               May_alias
    const int* p         Mutable      Const                 May_alias
    int* const p         Const        Mutable               May_alias
    volatile int* p      Mutable      Mutable, Volatile     May_alias
    int* restrict p      Mutable      Mutable               Restrict
    v}

    `p` and `*p` are two places here. So are a struct and each of its members,
    and a slice and each of its elements: `const int[] xs` is a slice of
    elements that cannot be assigned to, in a variable that can.

    {1 The types} *)

(** Whether a place can be assigned to. [Const] is `const`. *)
type constness = Mutable | Const

(** Whether reads and writes of a place can be left out or moved. *)
type volatility =
  | Stable
  | Volatile
      (** `volatile`: each read and write happens, once and in order, so that
          `*p + *p` is two reads. *)

type access = { constness : constness; volatility : volatility }
(** What can be done with something: with a variable or a member itself, or with
    what a pointer points to when it is reached through that pointer. *)

(** What the address of a place is a multiple of, in bytes. It is always a power
    of 2. Like an {!access} it is about a place, and not about the value there,
    and only a typedef of a C header gives another one than [Own]:

    {v
    typedef struct desc desc_t __attribute__((aligned(16)));     More 16
    typedef unsigned packed_uint __attribute__((aligned(1)));    Less 1

    desc_t d;                the place d is More 16
    desc_t *p = &d;          so is *p, and p itself is Own
    struct desc copy = d;    the place copy is Own
    v}

    [Less] and [More] are about the alignment of the type, which this library
    does not know: a [Less 4] is never given to an `int`, as that is its [Own].
    So two alignments of one type are the same only if they are equal. *)
type alignment =
  | Less of int  (** less than the type's own *)
  | Own  (** that of the type: 4 for an `int` *)
  | More of int  (** more than the type's own *)

(** Whether a pointer can point to what others point to. *)
type aliasing =
  | May_alias
  | Restrict
      (** `restrict`: what it points to is reached only through it, as C has it.
          The compiler does not check that a program keeps this promise. *)

type qualifiers = { access : access; aliasing : aliasing }
(** The qualifiers written at one place in a type. In [int* const restrict p],
    they are the two after the `*`: the `const` is about [p] and the `restrict`
    about its pointer. *)

(** {1 Without qualifiers} *)

val full_access : access
(** [Mutable] and [Stable]: nothing is written. *)

val read_only : access
(** [Const] and [Stable]: only `const` is written. *)

val unqualified : qualifiers
(** No qualifier is written. *)

(** {1 Putting two together} *)

val both_access : access -> access -> access
(** [both_access a b] allows only what both [a] and [b] allow. It is [Const] if
    either is, and [Volatile] if either is.

    For a member it puts together the access to the struct and that of the
    member. With `const Point* p`, the member `p.y` is [Const], though it is
    declared as `int y;`.

    It also says if a pointer can be converted, as `int*` can to `const int*`,
    but not the other way. That is so when the new type has every qualifier of
    the old one, so that [both_access from into = into]:

    {v
    from       into                both_access       converts
    int        const int           Const             yes
    const int  int                 Const             no, it would drop `const`
    volatile   const volatile      Const, Volatile   yes
    v} *)

val relative_alignment : own:int -> int -> alignment
(** [relative_alignment ~own bytes] is an alignment of [bytes], for a type whose
    own one is [own]. For an `int`, 16 is [More 16] and 4 is [Own]. *)

val promises : from:alignment -> into:alignment -> bool
(** [promises ~from ~into] is whether a place with the alignment [from] is also
    one with the alignment [into], of the same type. It says if a pointer can be
    converted:

    {v
    from       into       promises
    More 16    Own        true
    Own        Less 1     true
    Own        More 16    false: its address may only be a multiple of 8
    More 16    More 32    false
    v} *)

val both : qualifiers -> qualifiers -> qualifiers
(** [both a b] has each qualifier that [a] or [b] has. If a C header has
    `typedef const int fixed;`, then a `fixed volatile x` is `const` by its
    definition and `volatile` by its use, so it is both. *)

(** {1 Text} *)

val qualifiers_text : qualifiers -> string option
(** [qualifiers_text qualifiers] is how they are written, always in the order
    `const volatile restrict`. It is [None] if there are none. *)

val place_text : alignment -> qualifiers -> string option
(** [place_text alignment qualifiers] is what a message or the text of Core
    writes beside the type of a place. As with {!qualifiers_text}, that is
    before an `int` and after a pointer:

    {v
    alignas(16) const int            a `const int` at a multiple of 16
    alignas(16) int*                 a pointer to an `int` at a multiple of 16
    int* alignas(16)                 a pointer that is itself at a multiple of 16
    v} *)
