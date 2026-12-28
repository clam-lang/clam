(** What the machine a program is compiled for decides about C's types. The C
    that is generated checks, when it is compiled, that these are right.

    {v
    target          char        int64_t      wchar_t         long double
    macOS arm64     signed      long long    int             as double
    macOS amd64     signed      long long    int             80 bits
    Linux amd64     signed      long         int             80 bits
    Linux arm64     unsigned    long         unsigned int    128 bits
    v}

    What is the same on all of them is not here, such as the 32 bits of an `int`
    and the 64 of a `long`: [Integer] has those. *)

type t = {
  char : Integer.sign;  (** of `char` *)
  int64 : Integer.rank;  (** of the type `int64_t` is *)
  wchar : Integer.t;  (** the type `wchar_t` is *)
  long_double : Floating.extended;
}

val host : t
(** The machine the compiler was built for, which is the only target so far. *)
