(** Checks that are sure to fail. *)

type t = { at : Source.Span.t; undefined : Constant.undefined }

val in_function : Typed.fn -> t list
(** Each operation that fails whenever it is evaluated, by what is constant in
    it. Code that a constant condition leaves out is not looked at, as in
    [sizeof(long) == 8 ? x >> 32 : 0]. *)
