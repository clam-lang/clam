(** How far the members of each struct, union and enum union of a file are read.
    {!Elaborate} reads them when they are needed, as a constant in a type can
    call a function that uses a struct:

    {v
    type Pair = struct { int a; int b; };

    constexpr int area(int a, int b) {
        Pair p = { a, b };
        return p.a * p.b;
    }

    int[area(2, 3)] cells = {};      needs the members of `Pair`
    v}

    {v
    waiting  ------->  being read  ------->  read  ------->  known
              first                 its own         what it
              needed                members         needs first
                                                    is read too
    v}

    {1 What a body needs first}

    A body is known only when every body that it holds is. The caller says which
    those are, once the members are read:

    {v
    type Line = struct { Point from; Point to; };      Line needs Point
    type Node = struct { int value; Node*? next; };    Node needs nothing
    v}

    Bodies that need each other have no end, and are an error of the program.
    They are found as the groups of a depth-first walk (Tarjan's algorithm), so
    each body is walked through once, however many others need it:

    {v
    type A = struct { B b; };        needs B
    type B = struct { A a; C c; };   needs A and C
    type C = struct { int x; };      needs nothing

    groups, each after what it needs:    C    A, B
    v}

    {1 A body that needs itself through a call}

    {v
    type Buf = struct { int[size()] cells; };
    constexpr int size() { Buf b = {}; return 1; }
    v}

    The members of `Buf` are being read when `size` is checked, and that needs
    the members of `Buf`. So {!read} is called within a {!read}, and the inner
    one gives `Buf` back, as the one that could not be read. *)

module Body_id := Symbol.Body_id

type ('waiting, 'members) t
(** ['waiting] is what the caller needs to read the members of a body, and
    ['members] is what it then knows about them. *)

val create : unit -> ('waiting, 'members) t

val wait : ('waiting, _) t -> Body_id.t -> 'waiting -> unit
(** [wait t id waiting] is for a body [id] whose members are not read yet. If
    [id] is being read already, it waits again after that, and is read twice. *)

val waiting : ('waiting, _) t -> Body_id.t -> 'waiting option
(** [waiting t id] is what {!wait} was given for [id], until its own members are
    read. *)

val is_known : _ t -> Body_id.t -> bool
(** [is_known t id] is whether there is nothing left to read for [id]. It is
    [true] for a body that {!wait} was never called with. *)

type 'members members = {
  found : 'members;
  needs : Body_id.t list;  (** what has to be known before the body is *)
}
(** What is read of one body. *)

type ('waiting, 'members) steps = {
  read_members : Body_id.t -> 'waiting -> 'members members option;
      (** [read_members id waiting] reads the members of [id]. It can call
          {!read} itself. It is [None] if they cannot be read now, as one of
          them is being read further out. Then [id] goes on waiting. *)
  settle : Body_id.t -> 'members -> unit;
      (** [settle id members] is called when all that [id] needs is known, just
          before [id] is. *)
  break_cycle : (Body_id.t * 'members) list -> Body_id.t * 'members members;
      (** [break_cycle group] is called with bodies that need each other, or
          with one that needs itself. It is one of them with members that need
          fewer of them. The last one in the file comes first in [group],
          whichever was read first. *)
}

val read :
  ('waiting, 'members) t ->
  ('waiting, 'members) steps ->
  Body_id.t list ->
  Body_id.t option
(** [read t steps ids] reads [ids] and all that they need, unless they are known
    already. It is a body that could not be read, if there is one: one that is
    being read by a {!read} that this one is called within. *)

val members : (_, 'members) t -> Body_id.t -> 'members members option
(** [members t id] is what was read of [id], if [id] is not known because
    something that it needs is not. *)

val replace_members : (_, 'members) t -> Body_id.t -> 'members members -> unit
(** [replace_members t id members] puts [members] in the place of those that
    {!members} gives for [id], such as ones that need less. *)
