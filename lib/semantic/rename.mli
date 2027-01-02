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
  text : string;
  spans : Source.Span.t list;
      (** of the names to change, in the order of [text] *)
}

type t = {
  word : string;  (** the name as it is spelled now, as `compare` *)
  files : file_edits list;  (** each file that has a name to change, once *)
}
(** What a rename changes. *)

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
  | Not_an_identifier of string  (** the new name, as `1x` *)
  | Keyword of string  (** the new name, as `int` *)

val refusal_message : refusal -> string
(** [refusal_message refusal] is what to tell the user:

    {v
    cannot rename `abs`, which a C header declares
    cannot rename while `/src/main.clm` has errors
    `int` is a keyword
    v} *)

val at : Workspace.t -> Path.t -> Source.Offset.t -> (t, refusal) result
(** [at workspace path offset] is each name that a rename of the name at
    [offset] in the file at [path] changes. These are the names spelled like it
    that stand for one of a set of things, which starts with what the name at
    [offset] stands for and grows by what is matched by name
    ({!Instances.matched_by_name}), in every file that can name one of them.

    A name of a module, a functor or a module type is one where it is bound
    ({!Named.name}): renaming `t` of [module t = s;] does not rename `s`, or
    another alias `t` of `s` in another file.

    The files that can name something are those of its module, and each that
    includes that module, directly or through others. Each is checked once. A
    name that a function declares is named only in its file.

    It is refused if a file that it checks has errors, and for each [refusal]
    above but the last two. *)

val check_new_name : string -> (unit, refusal) result
(** [check_new_name name] is whether [name] can be the new name: a word that the
    lexer reads as one name and that is no keyword. It is [Not_an_identifier]
    for `1x`, `a b` and [`x`] in backticks, and [Keyword] for `int` and
    `module`. *)
