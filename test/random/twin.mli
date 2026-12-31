(** Random programs in Clam and in OCaml, to see that the two agree.

    Clam's modules follow OCaml, so a program that uses little else can be
    written in both. A test makes such programs, and OCaml says what has to come
    out of each: whether it is accepted, and what it prints.

    {v
    module type Any { type Key; int go(); }      module type Any = sig
                                                   type key val go : unit -> int
                                                 end
    module f(elem : Any) {                       module F (Elem : Any) = struct
        type T = elem::Key*;                       type t = Elem.key ptr
        module inner = elem;                       module Inner = Elem
    }                                            end
    v}

    A program is a value of the types below, and {!compare_with_ocaml} writes it
    in both languages.

    Every program can use the module type `common::Any`, which is the one above,
    and the modules `x`, `y` and `z`, which have it. The keys of `x` and `z` are
    one type, and that of `y` is another. *)

type path = string list
(** [["a"; "inner"; "T"]] for `a::inner::T`. *)

type parameter = { name : string; module_type : path }

(** What a module type declares. *)
type specification =
  | Some_type of string  (** `type T;` *)
  | Some_go  (** `int go();` *)
  | Some_module of { name : string; module_type : path }
      (** `module inner : common::Any;` *)
  | Same_module of { name : string; is : path }  (** `module again = inner;` *)
  | Some_functor of {
      name : string;
      parameters : parameter list;
      makes : specification list;
    }  (** [module f(elem : common::Any) : { type T; };] *)

type module_ =
  | At of path  (** `a::inner` *)
  | Applied of { functor_ : path; arguments : path list }  (** `a::f(x, y)` *)

type type_ =
  | Same_type of path  (** `a::T` *)
  | Pointer_to of path  (** `a::T*` *)
  | Struct_with_pointer_to of path  (** [struct { a::T* to; }], a new type *)

type declaration =
  | Module_type of { name : string; declares : specification list }
  | Module of { name : string; is : module_ }
  | Module_with_type of { name : string; module_type : path; is : module_ }
      (** `module a : S = b;` *)
  | Module_with_key of { name : string; is : path }
      (** `module a : common::Any<Key = b::Key> = b;` *)
  | Functor of {
      name : string;
      parameters : parameter list;
      body : declaration list;
    }
  | Written of {
      name : string;
      module_type : path option;
      body : declaration list;
    }  (** [module name { ... }] or [module name : S { ... }] *)
  | Type of { name : string; is : type_ }
  | Go of path list
      (** An `int go()` that counts its calls, and calls each of these modules'
          own `go`. The result tells how often, and in which order. *)
  | Converts of { name : string; from : path; into : path }
      (** A function that takes an `a::T*` and returns it as a `b::T*`, so it is
          an error unless the two types are the same. *)
  | Function of { name : string; gives : int; adds : path list }
      (** [int name() { return gives + a::f() + g(); }] *)
  | Using of path  (** `using module a::inner;` *)

type file = {
  name : string;
  interface : specification list option;
  body : declaration list;
}
(** A module in a file of its own. With an [interface], which is its `.clmi`,
    others only know of it what that declares. *)

(** What has to come of a program. *)
type expected =
  | As_ocaml_says  (** The generator does not know whether it is right. *)
  | Accepted
  | Error of string
      (** Clam gives one error, whose message starts with this, and OCaml
          rejects the program. A name that the program has at the top is another
          one in the message: see {!compare_with_ocaml}. *)
  | Accepted_unlike_ocaml
      (** Clam has one type where OCaml has two, so OCaml rejects the program.
          What it prints is compared with what OCaml prints without its
          {!Converts}. *)

type program = {
  files : file list;
      (** Modules in files of their own, each of which can use those before it.
      *)
  main : declaration list;  (** This can use all of them. *)
  calls : path list;
      (** The modules of [main] whose `go` is called and printed, in order. *)
  expected : expected;
}

val check_by_clam : program -> string list
(** [check_by_clam program] is the message of each error that Clam has for
    [program], in the order of the source. It raises if the compiler does. *)

val compare_with_ocaml : count:int -> (Random.State.t -> program) -> unit
(** [compare_with_ocaml ~count make] makes [count] programs, the same ones in
    each run. It prints how many both compilers accept, with the same output,
    and how many both reject. Each program on which they do not agree, or that
    is not as [expected], is printed in both languages, with what each says.

    What a program has at the top gets a name that no other program has, as
    `p3_m0` for the `m0` of the third.

    OCaml is the `ocaml` on the `PATH`, which comes with the compiler that
    builds Clam. *)
