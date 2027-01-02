(** The warnings for the uses of what is `[[deprecated]]`.

    {v
    [[deprecated("use `next`")]] int before(int n) {
        return n - 1;
    }

    int main() {
        return before(1);
    }

    warning: use of deprecated function `before`
      6 |      return before(1);
        |             ^^^^^^ this is deprecated
        = note: use `next`
    v}

    The phases note what each name of a file stands for, and with it what the
    attribute says at its declaration ({!Named.name}). So nothing is looked up
    here, and a file with no such use costs one look at each name. *)

val warnings :
  Ast.file ->
  Named.name list ->
  filled:Named.deprecated_member_filled list ->
  Source.Diagnostic.t list
(** [warnings file names ~filled] is a warning for each of [names], the names of
    [file], that uses something deprecated, and for each of [filled], a value in
    [file] that is for a deprecated member without its name. There is none for a
    use in a declaration that is deprecated itself, as one old function can call
    another, also if only its declaration in the [.clmi] says so. A name that is
    in [names] twice is warned of once. *)
