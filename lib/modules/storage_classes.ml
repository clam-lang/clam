type declares = Variable | Function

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

type combination = Combine | Repeated | Contradict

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
  | (Static | Extern | Constexpr | Thread_local | Register), Auto
  | Thread_local, (Static | Extern)
  | (Static | Extern), Thread_local
  | Constexpr, (Static | Register)
  | (Static | Register), Constexpr ->
      Combine
  | Constexpr, (Extern | Thread_local) | (Extern | Thread_local), Constexpr -> (
      match declares with Variable -> Contradict | Function -> Combine)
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
