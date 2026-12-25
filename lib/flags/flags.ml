open Cmdliner

let each letter ~docv ~doc =
  Arg.(value & opt_all string [] & info [ letter ] ~docv ~doc)

let include_paths =
  each "I" ~docv:"DIR"
    ~doc:
      "Look for C headers in $(docv), before the directories of the C compiler."

let defines =
  each "D" ~docv:"MACRO[=VALUE]"
    ~doc:
      "Define $(docv) before every C header. The value is 1 if there is none."
