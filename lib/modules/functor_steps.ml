let text ({ module_id; _ } as functor_ : Symbol.Application.functor_) =
  Symbol.Module_id.name module_id :: Symbol.Application.path functor_
  |> String.concat "::"

(* A module of the interface and the one that defines it can have one name. *)
let is_shown ({ user; applies } : Symbol.Application.step) =
  Symbol.Application.functor_of_user user
  |> text
  |> String.equal (text applies)
  |> not

let note ({ user; applies } : Symbol.Application.step) : Source.Diagnostic.note
    =
  let does, functor_ =
    match user with
    | Body_of functor_ -> ("applies", functor_)
    | Definition_of functor_ -> ("is defined as", functor_)
  in
  Note (Format.asprintf "`%s` %s `%s`" (text functor_) does (text applies))

let notes steps = List.filter is_shown steps |> List.map note

let rec to_functor functor_ = function
  | [] -> []
  | user :: outer ->
      to_functor (Symbol.Application.functor_of_user user) outer
      @ [ { Symbol.Application.user; applies = functor_ } ]
