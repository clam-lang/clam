(** What is needed of libclang, clang's stable C interface. A unit is never
    freed, and everything read from it can be used until the program ends. *)

type unit_
type cursor
type ty

val parse :
  ?others:(Path.t * string) list ->
  args:string list ->
  path:Path.t ->
  string ->
  unit_ option
(** Parse the text as if it were the file at that path, which need not exist.
    [others] are more such files, which it can include. [None] when clang gives
    nothing at all. *)

type place = {
  file : Path.t option;
  line : int;  (** of what a macro expands to, where the macro is used *)
  offset : int;
}

type error = { message : string; place : place }

val errors : unit_ -> error list

type warning = {
  message : string;
  flag : string;  (** what turns it on, such as [-Wformat] *)
  place : place;
}

val warnings : unit_ -> warning list

val files : unit_ -> Path.t list
(** Every file that was read, with the one that was parsed. *)

val included : unit_ -> Path.t list
(** The files that the one that was parsed includes itself, in order. *)

(** {1 Declarations} *)

type kind =
  | Function
  | Variable
  | Typedef
  | Struct
  | Union
  | Enum
  | Enumerator
  | Field
  | Macro
  | Reference  (** an expression that is the name of something *)
  | Wrapper  (** parentheses, or a conversion that is not written *)
  | Asm_label
  | String_literal  (** Its name is its text, with the escapes of C. *)
  | Other

val declarations : unit_ -> cursor list
(** At the top level, in order, with the macro definitions. *)

val children : cursor -> cursor list
val kind : cursor -> kind
val name : cursor -> string
val place : cursor -> place
val type_ : cursor -> ty

val tokens : unit_ -> cursor -> string list
(** What it is written as. That of a macro starts with its name. *)

val definition : cursor -> cursor option
(** Of a struct or an enum, the declaration that has its members. *)

val parent : cursor -> cursor
(** What it is written in: a struct, or the whole file. *)

val equal : cursor -> cursor -> bool

val referenced : cursor -> cursor
(** What a [Reference] names. *)

val is_function_like : cursor -> bool
(** Of a macro. *)

val is_anonymous : cursor -> bool

val is_anonymous_member : cursor -> bool
(** Whether it is a struct or a union that is a member with no name. *)

val bit_width : cursor -> int option
(** Of a member that is a bit-field. *)

type linkage =
  | External  (** there is a symbol to link against, in some other file *)
  | Internal  (** `static`, or `inline` with no `extern` *)

val linkage : cursor -> linkage

val is_thread_local : cursor -> bool
(** Of a variable. *)

val offset : cursor -> int
(** Of a field, in bits. *)

val underlying : cursor -> ty
(** What a typedef stands for. *)

val enumerator_value : enum:cursor -> cursor -> Z.t

val enum_type : cursor -> ty
(** The integer type of an enum. *)

val integer_value : cursor -> Z.t option
(** Of a variable, the value of its initializer when that is a constant. *)

val floating_value : cursor -> Floating.value option
(** The same, of a floating type. *)

(** {1 Types} *)

type shape =
  | Void
  | Bool
  | Integer of Integer.t
  | Floating of Floating.t
  | Pointer of ty
  | Record of cursor  (** a struct or a union *)
  | Enumeration of cursor
  | Function_type
  | Array of { element : ty; length : int }
  | Unsized_array of ty
      (** of these elements, with no length or one that is not constant *)
  | Invalid  (** of a declaration with an error *)
  | Unknown_shape

val shape : ty -> shape
(** With typedefs looked through. *)

val text : ty -> string
(** As C writes it. *)

val is_const : ty -> bool
val is_volatile : ty -> bool
val is_restrict : ty -> bool

val is_non_null : ty -> bool
(** Whether it is marked as never null, by `_Nonnull` or a pragma. *)

val size : ty -> int
(** In bytes, of a type that has a size. *)

val member_offset : ty -> string -> int
(** In bits, of a member of a struct or a union, or of an anonymous one in it.
    Negative if there is none. *)

val alignment : ty -> int
(** Without what a typedef on the way adds. *)

type signature = { result : ty; params : ty list; is_variadic : bool }

val signature : ty -> signature
(** Of a function's type. *)
