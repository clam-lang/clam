module Diagnostic = Source.Diagnostic

type t = { path : string list; name : string; static : C_include.static }

let kind_and_name : C_include.static -> string * string = function
  | Static_variable name -> ("variable", name)
  | Static_function name -> ("function", name)

(* `counter`, or how a macro or a pointer leads to it. *)
let leads_to { path; name; static } =
  let _, static = kind_and_name static in
  let shown = String.concat "::" (path @ [ name ]) in
  if String.equal name static then
    Format.asprintf "`%s`, of which each C file has its own" shown
  else
    Format.asprintf "`%s`, which uses `%s`, of which each C file has its own"
      shown static

(* [call_instead] is the help for a function. *)
let not_supported ~what ~label ~reason ~call_instead { static; _ } span =
  let kind, _ = kind_and_name static in
  let help : string =
    match static with
    | Static_variable name ->
        Format.asprintf
          "declare `%s` as `extern` in the header, and define it in one C file"
          name
    | Static_function name -> call_instead name
  in
  Diagnostic.error span ~label ~notes:[ Note reason; Help help ]
    (Format.asprintf "%s a `static` %s of a C header is not supported" what kind)

let in_module_that_calls name =
  Format.asprintf
    "use a module in braces, with a function that calls `%s`, in place of the \
     header"
    name

let in_interface ~what static =
  not_supported static ~what
    ~label:(Format.asprintf "has %s" (leads_to static))
    ~reason:"each file that includes this one would use a copy of its own"
    ~call_instead:in_module_that_calls

let in_module = in_interface ~what:"a module of the interface with"
let in_functor = in_interface ~what:"a functor of the interface with"

let used_by_functor =
  not_supported ~what:"a functor that uses"
    ~reason:
      "the code of a functor is in another C file than the module that applies \
       it"

let in_argument static =
  used_by_functor static
    ~label:(Format.asprintf "gives the functor %s" (leads_to static))
    ~call_instead:in_module_that_calls

let in_body static =
  used_by_functor static ~label:(leads_to static)
    ~call_instead:
      (Format.asprintf
         "call `%s` in a function outside of the functor, and use that \
          function here")
