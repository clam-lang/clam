module Diagnostic = Source.Diagnostic

type t = { path : string list; name : string; static : string }

let declare_extern { static; _ } : Diagnostic.note =
  Help
    (Format.asprintf
       "declare `%s` as `extern` in the header, and define it in one C file"
       static)

(* `counter`, or how a macro or a pointer leads to it. *)
let leads_to { path; name; static } =
  let variable = String.concat "::" (path @ [ name ]) in
  if String.equal name static then
    Format.asprintf "`%s`, of which each C file has its own" variable
  else
    Format.asprintf "`%s`, which uses `%s`, of which each C file has its own"
      variable static

let in_interface ~what variable span =
  Diagnostic.error span
    ~label:(Format.asprintf "has %s" (leads_to variable))
    ~notes:
      [
        Note
          "each file that includes this one would read and change a copy of \
           its own";
        declare_extern variable;
      ]
    (Format.asprintf
       "%s of the interface with a `static` variable of a C header is not \
        supported"
       what)

let in_module = in_interface ~what:"a module"
let in_functor = in_interface ~what:"a functor"

let used_by_functor ~label variable span =
  {
    (Diagnostic.not_decided span
       ~notes:
         [
           Note
             "the code of a functor is in another C file than the module that \
              applies it";
           declare_extern variable;
         ]
       "a functor that uses a `static` variable of a C header is")
    with
    label = Some label;
  }

let in_argument variable =
  used_by_functor variable
    ~label:(Format.asprintf "gives the functor %s" (leads_to variable))

let in_body variable = used_by_functor variable ~label:(leads_to variable)
