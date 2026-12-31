open Cmdliner

let repeated_option letter ~docv ~doc =
  Arg.(value & opt_all string [] & info [ letter ] ~docv ~doc)

let path = Arg.conv ((fun text -> Ok (Path.of_string text)), Path.pp)
let paths = Term.map (List.map Path.of_string)

let include_paths =
  repeated_option "I" ~docv:"DIR"
    ~doc:
      "Look in $(docv) for the modules and C headers that are included with \
       angle brackets. The C compiler's own directories come after it."
  |> paths

let defines =
  repeated_option "D" ~docv:"MACRO[=VALUE]"
    ~doc:
      "Define $(docv) before every C header. The value is 1 if there is none."

let features names ~docv ~doc =
  Arg.(value & opt_all (enum names) [] & info [ "f" ] ~docv ~doc)

let verify = "verify-intermediate-code"

let verify_doc =
  "`-fverify-intermediate-code` checks that the types in Core, which the \
   compiler makes of a module before it writes C, agree, and that its locals \
   are used correctly. It is for finding mistakes in the compiler."
