(** What a module is for those that include it, made once from the text of its
    interface and kept, so that the next check of a module that includes it
    neither parses nor reads that text again. It is to a [.clmi] what a [.cmi]
    is to an [.mli] in OCaml. The driver makes one for each [.clmi] that it
    reads for an [#include], or [.clm] where there is no [.clmi].

    {1 A walkthrough}

    {v
    // point.clmi
    type Point = struct { int x; int y; };

    // shape.clmi
    module point = #include "point";

    type Box = struct { point::Point low; point::Point high; };

    // main.clm
    module shape = #include "shape";

    int area(shape::Box b) {
        return (b.high.x - b.low.x) * (b.high.y - b.low.y);
    }
    v}

    The first check of `main.clm` reads `point.clmi`, then `shape.clmi`, and
    makes an artifact of each, which it puts in a {!Store}. The artifact of
    `shape` notes that its [#include "point"] found the module `point`, and the
    fingerprint of the artifact of `point` then.

    An editor checks `main.clm` again after each change to it. Each file that it
    includes is still read, as the text is a part of the fingerprint, but it is
    parsed only if its artifact cannot be used:

    {v
      shape.clmi   is its text the one that the artifact was made from?   yes
                   #include "point":
                     point.clmi   is its text the same?                   yes
                                  it includes nothing
                                  --> its artifact is used
                     the same module, with the same fingerprint?          yes
                   --> its artifact is used
    v}

    After an edit of `point.clmi`, its artifact is made again, with another
    fingerprint. So the one of `shape` is made again too, though its text is the
    same, and so is what it gives `main.clm`.

    {1 An artifact is a function of its inputs}

    What the driver makes of a file depends on its text, on the options, and on
    what each of its [#include]s gives: the artifact of a module of Clam, or the
    module of C headers. A file finds a type only in what it reaches, so what a
    sibling read does not count (`docs/internals/check.md`, "A file finds only
    the types of what it reaches"). Nor does an error in a sibling, which would
    otherwise stop the calls of `constexpr` functions in the file.

    So an artifact is kept with its {!inputs}, and its {!fingerprint} is a hash
    of them. It is made again when one of them is not as it was.

    The module of C headers is compared by its {!C_headers.header_module}
    [digest], and not by the names of the headers. What an import of C headers
    gives depends on the imports that were read before it in the same check, as
    a struct that an earlier import declared keeps its headers. *)

module Fingerprint : sig
  type t
  (** A hash that stands for a value: two with the same one are equal. *)

  val of_headers : (C_headers.header_module, string list) result -> t
  (** [of_headers imported] stands for what an import of C headers gave: the
      module, or what was wrong with the headers. *)
end

type options = {
  project_root : Path.t;  (** without symbolic links *)
  include_paths : Path.t list;  (** `-I` *)
  defines : string list;  (** `-D` *)
  constexpr_steps : int;  (** `-fconstexpr-steps` *)
  constexpr_depth : int;  (** `-fconstexpr-depth` *)
}
(** The options of the compiler that can change what a file is. The two limits
    decide whether a constant has a value, and so whether a length that calls a
    `constexpr` function is known. *)

(** What an [#include] of the file found. *)
type found =
  | Module of { module_id : Symbol.Module_id.t; fingerprint : Fingerprint.t }
      (** `#include "point"`: the module, with the {!fingerprint} of its
          artifact *)
  | No_module  (** `#include "point"` when there is no such module *)
  | Headers of Fingerprint.t
      (** `#include "<stdio.h>"`: what the import gave, by
          {!Fingerprint.of_headers} *)

type include_ = { written : Modules.file; found : found }
(** One [#include] in the file, as it is written, and what it found. *)

type inputs = {
  text : Fingerprint.t;
  options : options;
  module_id : Symbol.Module_id.t;
  origin : Symbol.Body_id.origin;
      (** whether the file is the `.clmi` or the `.clm` of the module. Both have
          one [module_id], but the structs of each have other ids. *)
  includes : include_ list;
      (** each [#include] in the order in which the driver followed it *)
}
(** All that an artifact is made from. *)

type constexpr = { uses : Resolve.t; checked : Check.constexpr_functions }
(** The `constexpr` functions of a file, outside of its functors. [checked] is
    their bodies and [uses] what each name in them stands for. A constant in a
    functor of the file can call one of them, and the functor is checked only
    when a module applies it:

    {v
    // cells.clm
    constexpr int width(int n) { return 2 * n; }

    module type Any { type Key; }

    module cells(elem : Any) {
        int[width(4)] held = {};        runs `width` for each module that
    }                                   applies `cells`
    v} *)

type contents = {
  names : Modules.t;  (** what the file declares *)
  types : Interface.t;  (** the types of what the file declares, and no more *)
  names_outside_functions : Named.name list;
      (** each name that the file writes outside of functions and what it stands
          for, for an editor *)
  applications : Interface.application list;
      (** the functors that the file applies, in order *)
  included_modules : Symbol.Module_id.t list;
      (** the modules that the [includes] of its {!inputs} found, whose types it
          reaches *)
  externs : Externs.seen;  (** the `extern` declarations that the file sees *)
  constexpr : constexpr;
  has_deprecated : bool;  (** as in {!Attributes.checked} *)
  diagnostics : Source.Diagnostic.t list;
      (** of the file, from the parser to `Externs`, sorted by position *)
}
(** What the driver needs of the file to go on as if it had read it. *)

type t = { inputs : inputs; fingerprint : Fingerprint.t; contents : contents }

val fingerprint : inputs -> Fingerprint.t
(** [fingerprint inputs] is the fingerprint of the artifact made from [inputs].
    It is a hash of each of them, so equal [inputs] give equal fingerprints,
    also in another run of the compiler. The driver needs it before the artifact
    is made, as the types of a module are kept with it. *)

val make : inputs -> contents -> t
(** [make inputs contents] is the artifact of [contents], which the driver made
    from [inputs], with the {!fingerprint} of [inputs]. *)

val text_fingerprint : string -> Fingerprint.t
(** [text_fingerprint text] is the fingerprint of the text of a file, for
    {!inputs}. *)

val found_equal : found -> found -> bool

val made_from :
  t ->
  options ->
  Symbol.Module_id.t ->
  Symbol.Body_id.origin ->
  text:string ->
  bool
(** [made_from t options module_id origin ~text] is whether [t] was made with
    [options], for the file of [module_id] that [origin] says, from [text]. The
    driver then still has to follow each of its [includes], and see that each
    finds the same. *)

(** The artifacts that the checks so far made, for the next one. A language
    server keeps one for as long as it runs, as it keeps a {!C_headers.Cache.t}.
    An artifact is found by the path of its file without symbolic links, and
    replaces the one there when the file is read again.

    For now it is only in memory, and it keeps the tree of each file beside its
    artifact. A check does not need the tree, but an editor asks for it to find
    the names in the file ([Driver.file]). *)
module Store : sig
  type artifact := t

  type entry = { artifact : artifact; tree : Ast.file }
  (** The artifact of a file, and the tree that its text was parsed to. *)

  type t

  val create : unit -> t

  val find : t -> Path.t -> entry option
  (** [find t path] is the last entry that was added for the file at [path],
      which is without symbolic links. *)

  val add : t -> Path.t -> entry -> unit
  (** [add t path entry] keeps [entry] for the file at [path], in the place of
      the one before. *)
end
