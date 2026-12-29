(** What a name is declared in, or a struct or enum is written in, inside the
    file that it is from. A {!Module_id} says which file that is.

    {v
    // main.clm
    module shape = #include "shape";     owner of what is declared
    int limit = 3;                       limit                      File
    module type Ord {
        type Key;                        Key                        Module_type
        int compare(Key* a, Key* b);     compare                    Module_type
    }
    module type Ints = Ord<Key = int>;   the compare of Ints        Module_type
    module s : Ord = shape;              the Key and compare of s   Module ["s"]
    module cell(elem : Ord) {            the Key of elem            Parameter ["elem"]
        type Cell = struct {             Cell                       Functor, "cell"
            elem::Key key;
        };
    }
    v}

    What depends on it:

    - What a module type or a functor declares is in no program by itself. So
      [Lower] leaves the bodies of its structs out of Core.
    - What a module with a module type has can be C's, though its module type
      does not say so. So [Lower] has every function and variable of a [Module]
      as one of Clam's, and [Mono] finds out what it is.
    - What is said of a type whose size is not known. For `Key` in `Ord` it is
      "the module type does not say what it is", and for `Stack` of `stack.clmi`
      "only `stack.clm` knows its definition". The `Key` of a parameter has a
      size, though it is not known yet which.

    It does not say which definition something is: {!Symbol.equal} and
    {!Body_id.equal} do not look at it. *)

type t =
  | File  (** the top level of the file, or a function in it *)
  | Module of string list
      (** a module in the file that has a module type, by its path from there:
          [[ "s" ]]. A symbol of it stands for one of the module that it is made
          from, which [Mono] puts in its place. *)
  | Module_type
      (** a module type, or an instance of one, as `Ord` and `Ints` *)
  | Parameter of string list
      (** a parameter of a functor, by its name: [[ "elem" ]]. A module in it
          has a longer path, as [[ "elem"; "inner" ]] for `elem::inner`. *)
  | Functor of { name : string; path : string list }
      (** the body of the functor [name]. [path] is as for a [Module], and is
          [[]] for what is in no module of the body. *)

val path : t -> string list
(** [path t] is the path from the file to [t], or [[]] for the file and for a
    module type. In a message that has to tell two types with one name apart, it
    comes after the name of the file: `main::s::Point`. *)

val inside : t -> string -> t
(** [inside t name] is the owner of what is in the module [name], where [t] is
    the owner of that module: [Module [ "s"; "inner" ]] for `inner` in
    [Module [ "s" ]]. In a module type it is [Module_type]. *)
