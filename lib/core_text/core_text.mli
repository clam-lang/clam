(** Core as text, for tests, for `clamc --emit-core` and for errors in the
    compiler itself. Nothing reads it back.

    It is written like Clam where Clam has the same thing. For

    {v
    int add(int[] a, int i) {
        return a[i] + 1;
    }
    v}

    it is

    {v
    int add(int[] a, int i) {
      unsigned long %2 = #check_index(i, a.len);
      int %3 = a.ptr[%2] + 1;
      return %3;
    }
    v}

    - A local that is not in the source is a number, as `%2`.
    - What Clam has no syntax for is written like a macro, as `#check_index`.
    - A label is `l2`.
    - What is from C is `extern::putchar` or `header::abs`.

    [editors/tree-sitter-clam-core] is its grammar, for editors.

    {1 Names that are not enough}

    A name has a number after it only if something else has the name too, so a
    plain name always means the only thing with that name. {!pp} knows the whole
    module, so for

    {v
    int f(int x) {
        int y = x;
        {
            int y = 2;
            x = y;
        }
        return x + y;
    }
    v}

    it writes

    {v
    int f(int x) {
      int y%1;
      y%1 = x;
      {
        int y%2;
        y%2 = 2;
        x = y%2;
      }
      int %3 = x + y%1;
      return %3;
    }
    v}

    Two structs with one name have their module and the offset of their body, as
    `tags::Pair@30` and `tags::Pair@129`. A struct without a name always has the
    offset, as `struct@38`. *)

(** {1 A part of one}

    What writes only a part can't tell whether something else has the same name,
    so it numbers every one: `x%0` for a local, `f#0` for a function and
    `Pair@30` for a struct. *)

val pp_ty : Format.formatter -> Core.ty -> unit

val pp_qualified_ty : Format.formatter -> Core.ty -> unit
(** [pp_qualified_ty ppf ty] writes [ty] for an error in the program, as
    [Ty.pp_qualified] does: each struct has its module, and no number, as in
    `bytes::Key[4]` or `coll::cell(int_ord)::Cell`. One with no name is
    `coll::cell(int_ord)::(unnamed)`, as its type does not say whether it is a
    struct or a union. *)

val pp_slot : Format.formatter -> Core.slot -> unit
(** [pp_slot ppf slot] writes the type of a place, with the qualifiers of the
    place itself: `int* const`. *)

val pp_place : Format.formatter -> Core.place -> unit
val pp_static : Format.formatter -> Core.static -> unit
val pp_operand : Format.formatter -> Core.operand -> unit
val pp_rvalue : Format.formatter -> Core.rvalue -> unit
val pp_stmt : Format.formatter -> Core.stmt -> unit

(** {1 A whole module} *)

val pp : Format.formatter -> Core.t -> unit
(** [pp ppf core] writes the module: its structs, then what it imports, its
    variables and its functions, with an empty line between them. *)
