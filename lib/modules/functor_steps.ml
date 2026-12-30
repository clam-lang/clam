type step = {
  functor_ : Symbol.Application.functor_;
  applies : Symbol.Application.functor_;
}

let rec between = function
  | functor_ :: (applies :: _ as rest) -> { functor_; applies } :: between rest
  | [ _ ] | [] -> []

let text ({ module_id; _ } as functor_ : Symbol.Application.functor_) =
  Symbol.Module_id.name module_id :: Symbol.Application.path functor_
  |> String.concat "::"

let note { functor_; applies } : Source.Diagnostic.note =
  Note (Format.asprintf "`%s` applies `%s`" (text functor_) (text applies))
