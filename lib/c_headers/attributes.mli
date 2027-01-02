(** Finds the attributes in a declaration of C as clang writes it
    ([Clang.head]). Libclang does not give what most of them say. *)

val in_head : string -> string list
(** [in_head head] is each attribute of the declaration [head] in order, without
    the brackets before it and with what comes after it. For

    {v __attribute__((cold)) int f(int *a [[gnu::nonnull]]) v}

    it is `cold)) int f(int *a ` and `gnu::nonnull]])`. The attributes of the
    parameters are there too. *)
