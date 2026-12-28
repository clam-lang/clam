(** Attributes, C23's `[[nodiscard]]`. Any can be written here, as `[[a, b(c)]]`
    with any tokens in the parentheses. Which exist is checked later. *)

val at_attributes : Machinery.state -> bool
(** [at_attributes st] is whether two opening square brackets come next. No type
    or expression starts so. *)

val attributes : Machinery.state -> Grammar_intf.attributes
(** [attributes st] reads any number of attribute specifiers, as `[[a]] [[b]]`,
    and is [Bare] if there is none. Each is an [AttrSpec] in the node that is
    open:

    {v
    [[a, b(c)]];

    AttrDecl
      AttrSpec
        '['
        '['
        Attr 'a'
        ','
        Attr
          'b'
          AttrArgs '(' 'c' ')'
        ']'
        ']'
      ';'
    v} *)
