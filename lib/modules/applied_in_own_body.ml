module Diagnostic = Source.Diagnostic

let error name ~label ~notes span =
  Diagnostic.error span ~label ~notes
    (Format.asprintf "functor `%s` is applied in its own body" name)

let by_itself ~name span =
  error name span
    ~label:(Format.asprintf "this is the body of `%s`" name)
    ~notes:
      [
        Note
          "each application is compiled separately, and these would never come \
           to an end";
      ]

let by_functor_inside ~name ~inside span =
  error name span
    ~label:(Format.asprintf "this is in the body of `%s`" name)
    ~notes:
      [
        Note
          (Format.asprintf
             "a functor cannot be applied in its own body, also not in the \
              body of a functor inside it, as `%s` is"
             inside);
        Help
          (Format.asprintf
             "declare a functor outside `%s` that takes the arguments of both"
             name);
      ]

let through_others (circle : Symbol.Application.step list) ~applied_by span =
  let shown =
    Option.fold applied_by ~none:[] ~some:(fun user ->
        let functor_ = Symbol.Application.functor_of_user user in
        functor_ :: Symbol.Application.functors_around functor_)
  in
  let is_shown ({ user; _ } : Symbol.Application.step) =
    let functor_ = Symbol.Application.functor_of_user user in
    List.exists (Symbol.Application.equal_functors functor_) shown
  in
  let is_definition ({ user; _ } : Symbol.Application.step) =
    match user with Definition_of _ -> true | Body_of _ -> false
  in
  let steps = List.filter (Fun.negate is_shown) circle |> Functor_steps.notes in
  match circle with
  | [] -> failwith "a circle of no functors"
  | { user; _ } :: _ ->
      let first = Symbol.Application.functor_of_user user in
      let leads =
        if List.exists is_shown circle then "leads back" else "leads"
      in
      let name = String.concat "::" (Symbol.Application.path first) in
      let label =
        Format.asprintf "this %s to `%s`" leads (Functor_steps.text first)
      in
      if List.for_all is_definition circle then
        Diagnostic.error span ~label ~notes:steps
          (Format.asprintf "functor `%s` is defined as itself" name)
      else
        let rule : Diagnostic.note =
          Note
            "a functor cannot be applied in its own body, also not through \
             others"
        in
        error name span ~label ~notes:(steps @ [ rule ])
