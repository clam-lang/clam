(** The parts of the grammar, and what each offers the others.

    A type can hold an expression, as in `int[n + 1]`, and an expression a type,
    as in `sizeof(T)`. So the parts need each other. Each is a functor over the
    signatures here, and [parser.ml] ties them together with [module rec].

    {v
    module    reads              needs    for example, for
    --------  -----------------  -------  --------------------------------------
    Types     int[4]*            Expr     the length of an array
                                 Decl     a static_assert in a struct
    Expr      a + f(b)           Types    sizeof(T), (T){ 1 }
    Stmt      if (a) { ... }     Expr     a condition
                                 Decl     a variable in a block
    Decl      int f() { ... }    Types    the type of what is declared
                                 Expr     an initializer
                                 Stmt     the body of a function
                                 Modules  a module among the declarations
    Modules   module m { ... }   Types    S<N = T>
                                 Expr     the condition of a module `switch`
                                 Decl     what is in the module
    v}

    {1 How the functions are used}

    Each reads tokens from the current one on, adds what it read to the tree and
    stops at the first token that isn't its own. When something is missing it
    reports that and returns as usual: none of them fails.

    Some take a [mark]. For those the caller has opened the node already, and
    they close it. Attributes are the reason. In `[[a]] int x;` they are read
    first, and belong in the node of the declaration, but only the `int` shows
    what kind of node that is. *)

open Machinery

(** What [type_or_expr] read. *)
type operand =
  | Type_operand  (** a [Type]: the operand of `sizeof(int)` *)
  | Either_operand
      (** a [TypeOrExpr]: the operand of `sizeof(T)`, where `T` can be a type or
          a variable *)
  | Expr_operand  (** an expression: the operand of `sizeof(a + 1)` *)

(** Whether parameters can end in `...`. They can in a type, as `int(char*,
    ...)*`, and not in a function that is declared. *)
type variadic = Variadic_allowed | Variadic_unsupported

(** Whether a declaration is one of a file or module, or is in a function. *)
type level = File_level | Block_level

(** Whether there were attributes before what is read: `[[a]];` is a declaration
    and `;` is an empty statement. *)
type attributes = Attributed | Bare

(** Whether a name was read where one is declared. *)
type named = Named | Unnamed

(** What a declared name declares. All but the name of a type definition come
    after a type, whose tokens are the range. C's `int x[3]` is reported with
    what to write in its place, which depends on this. *)
type declaring =
  | Variable of range
  | Parameter of range
  | Member of range
  | Type_name

(** What starts the parentheses of [if], [switch] and [while]. *)
type header =
  | Header_declaration_then_condition  (** [int n = f(); n > 0] *)
  | Header_declaration_alone
      (** [T*? p = g()]: the variable is the condition *)
  | Header_no_declaration  (** [n > 0] *)

(** What an expression statement or an item of a [for] held. An assignment is a
    statement and not an expression, so the caller gives it another node. *)
type expressed =
  | Assignment_read  (** [x = 1] *)
  | Expression_read  (** [f(x)] *)

module type EXPR = sig
  val expr : state -> unit
  (** [expr st] reads any expression, as an initializer. There is no comma
      operator, so it stops at a comma. An assignment is a statement, so one
      here is reported. *)

  val expression_or_assignment : state -> expressed
  (** [expression_or_assignment st] reads what an expression statement holds: an
      expression, or a target, an assignment operator and a value, as `x += 1`.
      It is read into the node that the caller has open. A comma after it is
      reported, as there is no comma operator. *)

  val expression_or_assignment_item : state -> expressed
  (** [expression_or_assignment_item st] reads one of the list in the first or
      last clause of a [for], as the `i++` of `i++, n += i`: an expression, or a
      target, an assignment operator and a value. A comma after it is left to
      the caller. *)

  val expression : state -> unit
  (** [expression st] reads C23's expression, where a comma would be the comma
      operator and not a separator: after `return`, or in parentheses. A comma
      is reported. *)

  val constant_expr : state -> unit
  (** [constant_expr st] reads a conditional-expression: any expression, up to
      an assignment operator. It is for the places that need a constant, as the
      width of a bit-field. Whether it is one is checked later. *)

  val parenthesised_operand : state -> unit
  (** [parenthesised_operand st] reads the operand of [typeof] and [alignas]: a
      type or an expression in parentheses. *)

  val macro_invocation : state -> unit
  (** [macro_invocation st] reads [#name], [#name "string"] or [#name(a, T)], at
      the macro name. *)
end

(** What was read as the type of a declaration. *)
type type_kind =
  | Rejected_tag
      (** it has a tag where only C allows one, as `struct foo;`, which was
          reported, so no name is expected after it *)
  | Function_type
      (** it ends with the parameters of a function. C's `int (x);` is read as
          such a type, `int(x)`, with no name after it *)
  | Other_type

module type TYPES = sig
  val type_ : state -> unit
  (** [type_ st] reads a whole type. It reports an error and reads nothing when
      none starts here. *)

  val type_kind : state -> type_kind
  (** [type_kind st] reads a whole type, as [type_] does, and is what kind of
      type it was. *)

  val type_in_definition : state -> unit
  (** [type_in_definition st] reads the type after the `=` of a [type]. A
      qualifier of the type itself, as in [const int] or [int* const], is an
      error. One inside it is not, as in [const int*]. *)

  val qualifiers : state -> Token.t option
  (** [qualifiers st] reads any number of qualifiers, and is the first of them.
  *)

  val type_or_expr : state -> stop:(Token.kind -> bool) -> operand
  (** [type_or_expr st ~stop] reads the operand of [typeof], [alignas], [sizeof]
      and [alignof], or a macro argument. [stop] holds for what can follow the
      operand, as its closing bracket.

      The parser does not know which names are types, so it can't always say
      what it read. This is what it does with a few operands:

      {v
      sizeof(int)       a Type                only a type has a keyword
      sizeof(const T)   a Type                only a type has a qualifier
      sizeof(a + 1)     an expression         no type has a `+`
      sizeof(T)         a TypeOrExpr          a type or a variable
      sizeof(f(x))      a TypeOrExpr          a function type or a call
      v}

      A [TypeOrExpr] carries both readings. For `sizeof(T(U, U[2]))` it is:

      {v
      TypeOrExpr                          as a type        as an expression
        Path 'T'                          returns a T      calls T
        NeutralArgs
          '('
          TypeOrExpr
            Path 'U'                      takes a U        with U
          ','
          TypeOrExpr
            Path 'U'                      and an array     and an element
            NeutralIndex '[' ELit ']'     of 2 U           of U
          ')'
      v}

      Name resolution picks one of the two, when it finds what `T` is. (The tree
      is shortened: the `2` is in the [ELit].) *)

  val type_or_expr_node : state -> unit
  (** [type_or_expr_node st] reads a [TypeOrExpr], at a name where
      [Lookahead.type_] finds a type that is [Name_like] or [Call_like]. *)

  val type_args : state -> unit
  (** [type_args st] reads [<T, auto>], at the [<]. *)

  val params : state -> variadic:variadic -> unit
  (** [params st ~variadic] reads [(T a, U)], at the [(], into the node the
      caller has open. *)

  val alignas : state -> unit
  (** [alignas st] reads `alignas(16)` or `alignas(T)`, at the `alignas`. *)

  val declared_name : state -> declaring -> named
  (** [declared_name st declaring] reads the name that is declared, if there is
      one. A C declarator around it is reported, as the `[3]` of `int x[3]`, and
      counts as a name. A keyword that was meant as a name does too. When it is
      [Unnamed] nothing was read or reported. *)
end

module type DECL = sig
  val declaration_only_first : Token.kind -> bool
  (** [declaration_only_first kind] is whether [kind] starts a declaration and
      no expression or statement, as `int`, `static` and `type` do. *)

  val declaration : state -> level:level -> unit
  (** [declaration st ~level] reads one declaration, with its attributes and the
      `;` or body that ends it. *)

  val declaration_after_attributes :
    state -> mark -> attributes:attributes -> level:level -> unit
  (** [declaration_after_attributes st m ~attributes ~level] reads a declaration
      into the node open at [m], after its attributes were read into that node,
      and closes it. [attributes] is whether there were any. *)

  val at_declaration : state -> bool
  (** [at_declaration st] is whether a declaration begins here, where an
      expression or an assignment could be too: the first clause of a [for]. *)

  val header_declaration : state -> header
  (** [header_declaration st] is for after the [(] of [if], [switch] or [while].
      It reads a declaration if one begins here, up to its [;], or up to the [)]
      when it is the condition. *)

  val declaration_list : state -> unit
  (** [declaration_list st] reads declarations up to a [}] or the end of the
      file: the contents of a file, a module body or a module type. What is no
      declaration is reported and skipped. *)

  val static_assert : state -> mark -> unit
  (** [static_assert st m] reads `static_assert(e, "message");`, at the
      `static_assert`, into the node open at [m], and closes it. *)

  val reject_c_header_name : state -> unit
  (** [reject_c_header_name st] reports C's [#include <stdio.h>], at the [<]
      after a macro invocation, and skips to the end of its line or a [;]. *)
end

module type MODULES = sig
  val module_declaration : state -> mark -> level:level -> unit
  (** [module_declaration st m ~level] reads a module, a functor or a module
      type, at [module], into the node open at [m], and closes it. One in a
      function is reported and then read as usual. *)

  val using_declaration : state -> mark -> level:level -> unit
  (** [using_declaration st m ~level] reads `using m::name;` or one of its other
      forms, at [using], into the node open at [m], and closes it. One in a
      function is reported and then read as usual. *)
end

module type STMT = sig
  val block : state -> unit
  (** [block st] reads a compound statement, at the [{]. *)

  val unbraced_block : state -> unit
  (** [unbraced_block st] reads the items of a block whose [{] is missing,
      through its [}]. *)

  val statement_only_first : Token.kind -> bool
  (** [statement_only_first kind] is whether [kind] is a keyword that starts a
      statement and no declaration, as `return` and `if` do. *)

  val lost_statements : state -> margin:int -> unit
  (** [lost_statements st ~margin] reads statements where a declaration should
      be. They are taken to be the rest of a function that lost its header or
      its [{]: block items for as long as they are indented past the column
      [margin], then the [}] after them.

      In this file `return` has nothing to be in. It is read with the [}] after
      it, and `h` is then declared as usual:

      {v
      int g();
          return 1;
      }
      int h();
      v} *)
end
