(** Finds the names that a rename changes, from the name at an offset. A name
    that two modules have because one is matched against the other is renamed in
    both, as ROTOR does for OCaml (Rowe et al., PLDI 2019, "Characterising
    renaming within OCaml's module system"). See [docs/internals/semantic.md],
    "A rename follows what is matched by name".

    {v
    // ord.clmi
    module type Ord {
        type Key;
        int compare(Key a, Key b);                the name asked about
    }
    // main.clm
    module ord = #include "ord";
    module ints {
        type Key = int;
        int compare(int a, int b) { ... }         ints is matched against Ord
    }
    module words {
        type Key = char*;
        int compare(char* a, char* b) { ... }     words is matched against nothing
    }
    module sorted(elem : ord::Ord) {
        int first(elem::Key* keys) {
            return elem::compare(keys[0], keys[1]);
        }
    }
    module a = sorted(ints);
    v}

    Renaming the `compare` of `Ord` changes it there, in `ints`, and in
    `elem::compare`, but not in `words`. It goes on from each of those, so
    another module type that `ints` is matched against is renamed too.

    The references ({!References}) are another relation: the names with the same
    definition. *)

type file_edits = {
  path : Path.t;  (** as {!Workspace.module_files} has it *)
  text : string;  (** of the file, as the rename read it *)
  spans : Source.Span.t list;
      (** of the names to change, in the order of the text *)
}
(** What a rename changes in one file. *)

(** Why a rename is refused. *)
type refusal =
  | No_name  (** the offset is on no name, as on a keyword *)
  | Errors_in of Path.t
      (** a file that the rename would change, or that matches modules against
          each other, has errors, so what it matches may not be known *)
  | Not_checked of { path : Path.t; failure : Driver.failure }
      (** such a file could not be checked *)
  | In_c_header of string  (** the name is of a C header, as `abs` *)
  | Built_in of string  (** the compiler declares it, as `size_t` *)
  | Outside_workspace of { word : string; module_ : Path.t }
      (** a module that no folder of the workspace has, and that is open in no
          editor, declares it. [module_] is the path of its files without the
          extension. *)
  | Member_in_module_type of string
      (** a member of a struct that a module type declares, as `first` in
          [module type Pairs { type Pair = struct { int first; }; }], or that an
          instance of it has. It is not decided yet what renames it. *)
  | Binding_unknown of { word : string; path : Path.t }
      (** a name [word] of a module, a functor or a module type in the file at
          [path] is bound in a module that is not known, so it is not known
          whether the rename changes it *)
  | Brings_in_another of {
      word : string;
      path : Path.t;
      other : Named.referent;
    }
      (** a `using` in the file at [path] brings in a thing that is renamed and
          [other], which is not, by one name, as `using lib::inner;` does where
          `lib` has [int inner = 3;] and [module inner { int depth = 1; }]. A
          rename at such a name is refused too. *)
  | Not_an_identifier of string  (** the new name, as `1x` *)
  | Keyword of string  (** the new name, as `int` *)
  | Clashes of { word : string; new_name : string; clash : Clash.t }
      (** With [new_name] in the place of [word], a name would stand for
          something else, or a file would have an error. Renaming `total` to
          `count` does both here: [int total = 1; int count = 2;] has the name
          `count` twice, and in [int add(int count) { return total + count; }]
          the `total` would be the parameter. *)

val refusal_message : refusal -> string
(** [refusal_message refusal] is what to tell the user:

    {v
    cannot rename `abs`, which a C header declares
    cannot rename while `/src/main.clm` has errors
    cannot rename `inner`: a `using` in `/src/main.clm` also brings in the module `inner`
    `int` is a keyword
    cannot rename `total` to `count`: `total` at `/src/main.clm:4:12` would stand for what `/src/main.clm:3:13` declares
    v}

    {!Clash.message} has the others of a [Clashes]. *)

val prepare :
  Workspace.t -> Path.t -> Source.Offset.t -> (Source.Span.t, refusal) result
(** [prepare workspace path offset] is the span of the name at [offset] in the
    file at [path], if a rename of it can go on. An editor asks this before it
    asks for the new name, as `sum` of [int sum(int a);] is [4..7].

    It reads only that name and the check of its file, so it is cheap: it
    refuses as {!at} does when there is no name, when that file has errors or
    cannot be checked, when the name stands for two things, and when what it
    stands for is of a C header, built in, a member of a struct in a module
    type, or bound in a module that is not known.

    The rest needs the other files, or the new name, so only {!at} refuses it:
    errors in another file, a [Binding_unknown] or a [Brings_in_another] found
    there, a declaration outside the workspace, which takes a list of every
    module file of the workspace, and a new name that is bad or [Clashes]. *)

val at :
  Workspace.t ->
  Path.t ->
  Source.Offset.t ->
  new_name:string ->
  (file_edits list, refusal) result
(** [at workspace path offset ~new_name] is each name that a rename of the name
    at [offset] in the file at [path] to [new_name] changes, in each file that
    has one. These are the names spelled like it that stand for one of a set of
    things, which starts with what the name at [offset] stands for and grows by
    what is matched by name ({!Instances.matched_by_name}), in every file that
    can name one of them.

    A name of a module, a functor or a module type is one where it is bound
    ({!Named.name}): renaming `t` of [module t = s;] does not rename `s`, or
    another alias `t` of `s` in another file.

    The files that can name something are those of its module, and each that
    includes that module, directly or through others. Each is checked once. A
    name that the body of a function declares is named only in its file, so only
    that is checked. A parameter is named only there too, but the files that
    include its module are checked: one that matches the module against a module
    type is an error if the two name their parameters differently.

    It is refused if a file that it checks has errors, and for each [refusal]
    above. [new_name] must be a word that the lexer reads as one name, and no
    keyword: it is [Not_an_identifier] for `1x`, `a b` and [`x`] in backticks,
    and [Keyword] for `int` and `module`.

    Each of the files is then checked once more with the new name in it, and the
    rename is refused if that is an error, or a name there stands for something
    else than before ({!Clash}). It never makes a name fit, as by writing
    `shape::count` for a `count` that a parameter hides. A new name that hides
    another where nothing uses that one is fine.

    What no check of a file shows is not found: that a program has no `main` any
    more, or that the C symbol of an `extern` function or variable is another.
*)
