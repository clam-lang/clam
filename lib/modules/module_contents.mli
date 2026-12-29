(** What a module declares, and what can be asked of it alone. A path through
    several modules is for {!Path_lookup}.

    For

    {v
    // main.clm
    module shape = #include "shape";
    using shape::Point;
    module type Ord { type Key; }
    int area(Point p) { return p.x * p.y; }
    v}

    the module `main` has

    {v
    entities         area    -> area#0, a function
    modules          shape   -> the module of shape.clmi
    module_types     Ord     -> Key#1
    used             Point   -> shape's Point, which only main.clm sees
    written          where Ord is written -> Body, with Key#1
    next_index       2, for the next symbol
    v}

    A module type is such a module too. It has `main` [around] it while it is
    read, as it can use what `main` declares. *)

include Module_contents_intf.S
