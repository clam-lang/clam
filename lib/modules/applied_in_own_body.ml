module Diagnostic = Source.Diagnostic

let error name ~label ~notes span =
  let never_ends : Diagnostic.note =
    Note
      "each application is compiled separately, and these would never come to \
       an end"
  in
  Diagnostic.error span ~label ~notes:(notes @ [ never_ends ])
    (Format.asprintf "functor `%s` is applied in its own body" name)

let by_itself ~name =
  error name ~label:(Format.asprintf "this is the body of `%s`" name) ~notes:[]

let through_others circle ~applied_in span =
  let is_shown functor_ =
    Option.exists (Symbol.Application.equal_functors functor_) applied_in
  in
  let notes =
    Functor_steps.between circle
    |> List.filter (fun ({ functor_; _ } : Functor_steps.step) ->
        not (is_shown functor_))
    |> List.map Functor_steps.note
  in
  match circle with
  | [] -> failwith "a circle of no functors"
  | first :: _ ->
      let leads =
        if List.exists is_shown circle then "leads back" else "leads"
      in
      error first.name span ~notes
        ~label:
          (Format.asprintf "this %s to `%s`" leads (Functor_steps.text first))
