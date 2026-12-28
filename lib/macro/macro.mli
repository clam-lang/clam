(** The built-in macros that expand to expressions. There is one so far.

    {v
    type Color = enum { RED, GREEN };
    int main() {
        auto c = #to_enum(Color, 1);     // GREEN
        auto d = #to_enum(Color, 7);     // an error: no enumerator is 7
        return c == d;
    }
    v}

    A value that is not known when the program is compiled is checked when it
    runs. *)

type conversion =
  | To_enum
      (** `#to_enum`: of an integer to an enum, checked to be the value of one
          of its enumerators *)

val conversion : Ast.expr_macro -> conversion option
(** [conversion macro] is which of them [macro] is, by its name alone: its
    arguments can still be wrong. It is [None] for another name. *)

val text : conversion -> string
(** [text conversion] is the macro as it is written: [#to_enum]. *)
