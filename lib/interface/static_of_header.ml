module Diagnostic = Source.Diagnostic
module Module_id = Symbol.Module_id

type user = Functors | Files_that_include_this_one | File of Module_id.t

type t = {
  path : string list;
  name : string;
  static : C_include.static;
  included_by : Module_id.t;
}

let other_copy user ~path ~name symbol static =
  let included_by =
    match Symbol.included_by symbol with
    | Some module_id -> module_id
    | None -> failwith "a name of a C header that no file includes"
  in
  match user with
  | File file when Module_id.equal file included_by -> None
  | File _ | Functors | Files_that_include_this_one ->
      Some { path; name; static; included_by }

let kind_and_name : C_include.static -> string * string = function
  | Static_variable name -> ("variable", name)
  | Static_function name -> ("function", name)

(* `counter`, or how a macro or a pointer leads to it. *)
let leads_to { path; name; static; _ } =
  let _, static = kind_and_name static in
  let shown = String.concat "::" (path @ [ name ]) in
  if String.equal name static then
    Format.asprintf "`%s`, of which each C file has its own" shown
  else
    Format.asprintf "`%s`, which uses `%s`, of which each C file has its own"
      shown static

let not_supported ~what ~label ~reason ~help { static; _ } span =
  let kind, _ = kind_and_name static in
  Diagnostic.error span ~label ~notes:[ Note reason; Help help ]
    (what (Format.asprintf "a `static` %s of a C header" kind)
    ^ " is not supported")

(* [call_instead] is the help for a function. *)
let one_copy ~call_instead { static; _ } =
  match static with
  | Static_variable name ->
      Format.asprintf
        "declare `%s` as `extern` in the header, and define it in one C file"
        name
  | Static_function name -> call_instead name

let in_module_that_calls name =
  Format.asprintf
    "use a module in braces, with a function that calls `%s`, in place of the \
     header"
    name

let in_interface ~what static =
  not_supported static ~what:(( ^ ) what)
    ~label:(Format.asprintf "has %s" (leads_to static))
    ~reason:"each file that includes this one would use a copy of its own"
    ~help:(one_copy static ~call_instead:in_module_that_calls)

let in_module = in_interface ~what:"a module of the interface with "
let in_functor = in_interface ~what:"a functor of the interface with "

let used_by_functor ~call_instead static =
  not_supported static
    ~what:(( ^ ) "a functor that uses ")
    ~reason:
      "the code of a functor is in another C file than the module that applies \
       it"
    ~help:(one_copy static ~call_instead)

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

let through_another_file ({ static; included_by; _ } as t) =
  let _, name = kind_and_name static in
  let file = Module_id.name included_by in
  not_supported t
    ~what:(Format.asprintf "using %s through another file")
    ~label:(leads_to t)
    ~reason:
      (Format.asprintf
         "`%s` includes the header, and is another C file than this one" file)
    ~help:
      (Format.asprintf
         "include the header here for a copy of its own, or use `%s` in a \
          function of `%s`"
         name file)
