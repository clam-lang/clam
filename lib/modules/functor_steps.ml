let text ({ module_id; _ } as functor_ : Symbol.Application.functor_) =
  Symbol.Module_id.name module_id :: Symbol.Application.path functor_
  |> String.concat "::"

(* A module of the interface and the one that defines it can have one name. *)
let is_shown ({ user; leads_to; given_to = _ } : Symbol.Application.step) =
  Symbol.Application.functor_of_user user
  |> text
  |> String.equal (text leads_to)
  |> not

let note ({ user; leads_to; given_to } : Symbol.Application.step) :
    Source.Diagnostic.note =
  let functor_ = Symbol.Application.functor_of_user user in
  let does =
    match (given_to, user) with
    | Some _, _ -> "gives"
    | None, Body_of _ -> "applies"
    | None, Definition_of _ -> "is defined as"
  in
  let to_ =
    Option.map
      (fun functor_ -> Format.asprintf " to `%s`" (text functor_))
      given_to
    |> Option.value ~default:""
  in
  Note
    (Format.asprintf "`%s` %s `%s`%s" (text functor_) does (text leads_to) to_)

let notes steps = List.filter is_shown steps |> List.map note

let rec to_functor functor_ = function
  | [] -> []
  | user :: outer ->
      to_functor (Symbol.Application.functor_of_user user) outer
      @ [ { Symbol.Application.user; leads_to = functor_; given_to = None } ]
