module Diagnostic = Source.Diagnostic

let not_decided ~label ~static span =
  let notes : Diagnostic.note list =
    [
      Note
        "the code of a functor is in another C file than the module that \
         applies it";
      Help
        (Format.asprintf
           "declare `%s` as `extern` in the header, and define it in one C file"
           static);
    ]
  in
  {
    (Diagnostic.not_decided span ~notes
       "a functor that uses a `static` variable of a C header is")
    with
    label = Some label;
  }

(* `counter`, or how a macro or a pointer leads to it. *)
let leads_to ~name ~static =
  if String.equal name static then
    Format.asprintf "`%s`, of which each C file has its own" name
  else
    Format.asprintf "`%s`, which uses `%s`, of which each C file has its own"
      name static

let in_argument ~name ~static =
  not_decided ~static
    ~label:(Format.asprintf "gives the functor %s" (leads_to ~name ~static))

let in_body ~name ~static = not_decided ~static ~label:(leads_to ~name ~static)

let in_code_of ~functor_ ~name ~static =
  not_decided ~static
    ~label:
      (Format.asprintf "the code of `%s` uses %s" functor_
         (leads_to ~name ~static))
