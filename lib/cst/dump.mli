val to_string : Green.t -> string
(** [to_string tree] is [tree] as indented text, for tests: a node's kind on a
    line, then its children two columns further in. A node that holds only
    tokens is one line, as the [TyBasic] here for `unsigned long x;`:

    {v
    File
      VarDecl
        Type
          TyBasic 'unsigned' 'long'
        Variable 'x'
        ';'
    v} *)
