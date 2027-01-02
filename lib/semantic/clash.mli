(** Finds what a rename would break: a name that would stand for something else
    with the new name in the text, or an error that the files would have. Each
    file is checked before and after, and the two are compared, so the rules for
    what a name stands for are only those of the compiler. See
    [docs/internals/semantic.md], "A rename is checked with the new name".

    Renaming the global `total` to `count` here changes what it returns:

    {v
    before                          after
    int total = 1;                  int count = 1;
    int add(int count) {            int add(int count) {
        return total + count;           return count + count;
    }                               }

    name            before          after
    total, line 1   the global      the global
    count, line 2   the parameter   the parameter
    total, line 3   the global      the parameter       a clash
    count, line 3   the parameter   the parameter
    v}

    What a name stands for has an id, but the ids of the two checks are not
    those of one text: a struct is known by its offset, which moves. So the ids
    are never compared across the two. The names are, by their place: two names
    that stand for one thing before must stand for one thing after, and two that
    stand for two things must still do. *)

type file = {
  before : Driver.analysis;  (** the check of the file, without errors *)
  after : Driver.analysis;  (** the check of it with the new name *)
  replaced : Replaced.t;  (** its text, from the one to the other *)
}
(** A file that the rename can change the meaning of. *)

type place = { path : Path.t; position : Source.Lines.position }
(** A place in the text of a file before the rename. *)

type t =
  | Stands_for_another of {
      spelled : string;
      use : place;
      declared : place option;
    }
      (** The name [spelled] at [use], which the rename changes, would stand for
          what already has the new name: the `total` of `return total + count;`
          above. [declared] is where that is declared, if a file of the rename
          declares it by that name. *)
  | No_longer_stands_for of {
      spelled : string;
      use : place;
      declared : place option;
    }
      (** The name [spelled] at [use], which the rename leaves as it is, would
          stand for something else, such as what is renamed: the `count` of
          [int add(int n) { return n + count; }], if `n` is renamed to `count`.
          [declared] is where what it stands for now is declared. *)
  | Would_be_error of {
      path : Path.t;
      position : Source.Lines.position option;
          (** [None] for an error about the file as a whole *)
      message : string;
      related : (place * string) list;
          (** the other places of the error, each with its label *)
    }
      (** The file at [path] would have an error, as that the name `count` is
          declared multiple times. *)

val message : t -> string
(** [message clash] is what a refusal says of [clash]:

    {v
    `total` at `/src/main.clm:4:12` would stand for what `/src/main.clm:3:13` declares
    `count` at `/src/main.clm:4:16` would no longer stand for what `/src/main.clm:1:5` declares
    it would be an error at `/src/main.clm:2:5`: the name `count` is declared multiple times (`/src/main.clm:1:5`: previous declaration of `count` here)
    v} *)

val find : new_name:string -> file list -> t option
(** [find ~new_name files] is a clash of the rename to [new_name] that [files]
    show, or [None] if each name in them stands for what it did and there is no
    error. [files] must have each file that declares something that is renamed,
    as there a name of it is known to stand for that.

    Of several clashes, the one that explains the others comes first:

    + an error at the new name itself, as that it is declared twice,
    + a name with the new name that stands for something else, as the `total` of
      `return total + count;`, which can also be a mismatched type,
    + any other error, as that a struct is not defined as in the interface,
    + any other name that stands for something else.

    It costs O(n log n) for the n names of [files]. *)
