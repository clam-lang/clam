open Ast

type t = Fit_together | Wrong of Source.Diagnostic.t | Syntax_error

(* What the declaration declares. `constexpr` is a storage class of a variable
   only. On a function it is as in C++, where it goes with any of the others. *)
type declares =
  | Typed_variable  (** `constexpr int N = 2;` *)
  | Inferred_variable  (** `constexpr auto N = 2;` *)
  | Function
  | Unreadable_variable
      (** `constexpr auto* N = &n;`, whose type is a syntax error, or `constexpr
          auto = 2;`, which has no name *)
  | Unreadable_function  (** [constexpr auto* f() { return &n; }] *)

let is_readable type_ = Option.is_some (Type.structure type_)

let declared_by_variables decl =
  let is_named variable = Option.is_some (Variable.name variable) in
  let has_name = List.exists is_named (Var_decl.variables decl) in
  match Var_decl.ty decl with
  | Some type_ when has_name && is_readable type_ -> Typed_variable
  | None when has_name -> Inferred_variable
  | Some _ | None -> Unreadable_variable

let declared_by_function decl =
  if Option.exists is_readable (Fn_decl.result decl) then Function
  else Unreadable_function

type storage_class =
  | Static
  | Extern
  | Auto
  | Constexpr
  | Thread_local
  | Register

let storage_class : Token.kind -> storage_class option = function
  | Static -> Some Static
  | Extern -> Some Extern
  | Auto -> Some Auto
  | Constexpr -> Some Constexpr
  | Thread_local -> Some Thread_local
  | Register -> Some Register
  | _ -> None

type combination = Combine | Repeated | Contradict | Auto_beside_type

let combination declares first second =
  match (first, second) with
  | Static, Static
  | Extern, Extern
  | Auto, Auto
  | Constexpr, Constexpr
  | Thread_local, Thread_local
  | Register, Register ->
      Repeated
  | Auto, (Static | Extern | Constexpr | Thread_local | Register)
  | (Static | Extern | Constexpr | Thread_local | Register), Auto -> (
      match declares with
      | Inferred_variable | Unreadable_variable | Unreadable_function -> Combine
      | Typed_variable | Function -> Auto_beside_type)
  | Thread_local, (Static | Extern)
  | (Static | Extern), Thread_local
  | Constexpr, (Static | Register)
  | (Static | Register), Constexpr ->
      Combine
  | Constexpr, (Extern | Thread_local) | (Extern | Thread_local), Constexpr -> (
      match declares with
      | Typed_variable | Inferred_variable | Unreadable_variable -> Contradict
      | Function | Unreadable_function -> Combine)
  | Static, (Extern | Register)
  | (Extern | Register), Static
  | Extern, Register
  | Register, Extern
  | Thread_local, Register
  | Register, Thread_local ->
      Contradict

let error declares (first, first_class) (second, second_class) =
  match combination declares first_class second_class with
  | Combine -> None
  | Repeated -> Some (Errors.repeated_specifier second ~first)
  | Contradict -> Some (Errors.contradicting_specifier second ~first)
  | Auto_beside_type -> Some (Errors.auto_beside_type second ~first)

(* [earlier] has no class twice, so there are never more than six. *)
let first_error tokens ~declares =
  let rec after earlier = function
    | [] -> None
    | (token : Token.t) :: rest -> (
        match storage_class token.kind with
        | None -> after earlier rest
        | Some class_ -> (
            let this = (token, class_) in
            match
              List.find_map
                (fun first -> error declares first this)
                (List.rev earlier)
            with
            | Some error -> Some error
            | None -> after (this :: earlier) rest))
  in
  after [] tokens

let check tokens ~declares =
  match (first_error tokens ~declares, declares) with
  | Some error, _ -> Wrong error
  | None, (Typed_variable | Inferred_variable | Function) -> Fit_together
  | None, (Unreadable_variable | Unreadable_function) -> Syntax_error

let of_variables decl =
  check
    (Var_decl.storage_specifiers decl)
    ~declares:(declared_by_variables decl)

let of_function decl =
  check (Fn_decl.storage_specifiers decl) ~declares:(declared_by_function decl)
