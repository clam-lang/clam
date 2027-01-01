(** Remembers what reading C headers found, from one check of a module to the
    next. A language server checks the same file at each change, and reading
    `<stdio.h>` with clang takes about 40 ms, while the rest of a small file
    takes less than one.

    What a reading finds depends on the readings before it in the same check: a
    header can conflict with one before it, and can complete a struct that one
    before it only declares. The symbols do not depend on them, as each is known
    by its {!Symbol.C_key}. So a reading is remembered after the ones before it,
    in a tree of all orders that were seen. This is a check of `main.clm` and
    then one of `table.clm`:

    {v
    start
      |
      +-- <stdio.h> --------------> what main.clm knows after it
      |     |
      |     +-- <ctype.h> --------> after both
      |
      +-- <stdlib.h> <string.h> --> what table.clm knows after it
    v}

    A check goes down the tree, one reading at a time. When it changes and
    checks `main.clm` again, it finds both of its readings there. One that is
    not there, or whose files have changed since, is read again and replaces the
    one there.

    The cache is kept for as long as the language server runs, and only grows. A
    new order of `#include`s adds to it. *)

type 'found t
(** What was found after each list of readings, ['found] for each. *)

val create : unit -> 'found t

type key = { configuration : Header_parse.configuration; headers : C_include.t }
(** What clang is given for one reading, apart from the files on the disk. *)

type 'found position
(** Where one check is in the tree: after the readings it did so far. *)

val start : 'found t option -> project_root:Path.t -> 'found position
(** [start cache ~project_root] is where a check of a module in [project_root]
    starts, with nothing read. With no [cache], nothing is remembered. *)

type 'found reading = {
  found : 'found;
  files : Path.t list;  (** each file that clang read *)
}

val read :
  'found position ->
  key ->
  keep:('found -> bool) ->
  (unit -> 'found reading) ->
  'found * 'found position
(** [read position key ~keep read] is what was found after the readings to
    [position] and then the one of [key], and where the check is after it.

    It calls [read] if that reading is not remembered, or if one of its files
    has changed since. Then it remembers what [read] gives, if [keep] says so,
    for the next check that comes the same way. If not, the rest of the check is
    not remembered, as it would come after a reading that is not. *)
