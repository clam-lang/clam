(** What makes a declaration of a C header the same one in two imports. A symbol
    or a struct of C is its key, so it is the same in every check, whatever was
    imported before it:

    {v
    module stdio = #include "<stdio.h>";
    module both = #include("<stdlib.h>", "<stdio.h>");

    stdio::printf      Linked "printf"
    both::printf       Linked "printf", the same function
    stdio::size_t      Typedef size_t, with the headers <stdio.h>
    both::size_t       Typedef size_t, with <stdlib.h> and <stdio.h>: another
    v}

    `int puts(const char* s);` is [Linked "puts"] in every import, as the linker
    has one `puts`. If two headers declare it differently, that is a conflict.

    A constant is no more than what it stands for. So `#define SIZE 4` in one
    header and `#define SIZE 8` in another have two keys, and no conflict.

    A typedef, as `typedef int Id;`, or a tag is a name of a type, and each
    import has its own, as for a macro. A type has no typedef in it, so the
    symbol is only for the name. [Modules.same_entity] takes two with the same
    type as one name where both are opened, as C does. *)

(** A struct or a union:

    {v
    struct shape { struct { int x; } corner; };
    typedef struct { int w; } Size;
    v}

    `struct shape` is [Tag "shape"], the one of `corner` is [Inside] that, and
    `Size` is [Untagged], by its place in the file. *)
type record =
  | Tag of string  (** `struct shape`, in every header *)
  | Untagged of {
      file : Path.t option;
          (** with symbolic links followed, as a header can be included by
              several paths *)
      offset : Source.Offset.t;
      name : string option;
    }
      (** a struct with no tag, by where it is written. The name is what a
          typedef gives it, as `Size` in [typedef struct { int w; } Size;]. It
          is a part of the key as a macro can declare several in one place. *)
  | Inside of { parent : record; index : int }
      (** a struct with no tag that is written inside [parent], by which of the
          nodes there it is *)

(** A function, a variable, a type name or a constant. *)
type t =
  | Linked of string  (** a function or a variable *)
  | Evaluated of { name : string; headers : C_include.t }
      (** a macro, or what is not the same in every C file, as a `static`
          function *)
  | Typedef of { name : string; headers : C_include.t }
      (** a typedef, or the name of a tag, as `struct stat` *)
  | Constant of { name : string; ty : string; value : string }
      (** a macro or an enumerator with a value, as C writes its type and value
      *)

val compare : t -> t -> int
val compare_record : record -> record -> int

val pp_record : Format.formatter -> record -> unit
(** [pp_record ppf record] writes where [record] is, for the text of Core that
    has to tell two structs of one name apart: [tag shape], [item.h:120], or
    [item.h:120.2] for the third node inside that one. *)
