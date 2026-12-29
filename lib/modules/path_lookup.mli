(** What a path stands for, in a module.

    A name that stands alone is looked for in the module, in what its `using`s
    bring in, and then in what is around it. For any other name of a path only
    what the module before it declares counts. {!Modules} has the steps with an
    example.

    {v
    draw::shape::Point

    draw       looked for from the inside out, as it is the first
    shape      in what draw declares
    Point      in what shape declares
    v} *)

include Path_lookup_intf.S
