(** Which statements of Core need a block around them, and how a block is left.

    There are two kinds. A [Block] says how long the variables declared in it
    last, and is only braces in the text of Core. A [Labeled] has a label before
    its braces, such as `l2:`, and `break l2;` leaves it from the inside. These
    functions leave either out where it would do nothing. *)

val labeled_if_left : State.t -> Core.label -> Core.stmt list -> Core.stmt list
(** [labeled_if_left st label body] is [body], in a block named [label] if
    anything in it breaks to [label]. Without a `continue`, for one, a loop
    needs no block around its body. *)

val unwrap_last_block : Core.stmt list -> Core.stmt list
(** [unwrap_last_block body] is [body]. If its last statement is a [Block], the
    statements in that take its place. It is for all that is in a function, a
    loop, an arm of an `if` or a block, where the last [Block] ends together
    with what it is in:

    {v
    int f(int n) {                      int f(int n) {
        {                                 {
            int m = n;                      int m;
            n = m;                          m = n;
        }                                   n = m;
        {                                 }
            int k = n;                    int k;
            return k;                     k = n;
        }                                 return k;
    }                                   }
    v} *)

val block_if_declares : State.t -> Core.stmt list -> Core.stmt list
(** [block_if_declares st body] is [body], in a [Block] if it declares a
    variable. A temporary does not count: nothing points to it, so it does not
    matter how long it lasts. *)

val leaving : State.t -> Core.label -> Core.stmt list -> Core.stmt list
(** [leaving st label body] is [body] and then a break to [label]. The break is
    left out if [body] already ends with a break or a return. *)

val or_fail :
  State.t ->
  Core.label ->
  Core.stmt_kind ->
  Core.failure ->
  at:Source.Span.t ->
  Core.stmt list
(** [or_fail st failed search failure ~at] is [search], a [Switch] that breaks
    to [failed] if it finds nothing, and the check that fails in that case.
    [search] must not go on to what follows it, so each of its other cases
    breaks out of a block around both. This is [#to_enum(Color, n)], for an enum
    of the values 0 and 1:

    {v
    l18: {
      l19: {                              failed
        switch (n) {                      search
          case 0: case 1: break l18;
          default: break l19;
        }
      }
      #fail "no enumerator";              failure
    }
    int %20 = (int)n;
    v} *)
