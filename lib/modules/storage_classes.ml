type declares = Typed_variable | Inferred_variable | Function

let variable decl =
  match Ast.Var_decl.ty decl with
  | Some _ -> Typed_variable
  | None -> Inferred_variable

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
      | Inferred_variable -> Combine
      | Typed_variable | Function -> Auto_beside_type)
  | Thread_local, (Static | Extern)
  | (Static | Extern), Thread_local
  | Constexpr, (Static | Register)
  | (Static | Register), Constexpr ->
      Combine
  | Constexpr, (Extern | Thread_local) | (Extern | Thread_local), Constexpr -> (
      match declares with
      | Typed_variable | Inferred_variable -> Contradict
      | Function -> Combine)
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
