let text ({ module_id; _ } as functor_ : Symbol.Application.functor_) =
  Symbol.Module_id.name module_id :: Symbol.Application.path functor_
  |> String.concat "::"

let note ({ user; applies } : Symbol.Application.step) : Source.Diagnostic.note
    =
  let does, functor_ =
    match user with
    | Body_of functor_ -> ("applies", functor_)
    | Definition_of functor_ -> ("is defined as", functor_)
  in
  Note (Format.asprintf "`%s` %s `%s`" (text functor_) does (text applies))

let rec to_functor functor_ = function
  | [] -> []
  | user :: outer ->
      to_functor (Symbol.Application.functor_of_user user) outer
      @ [ { Symbol.Application.user; applies = functor_ } ]
