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

type 'a feature = Plain of 'a | With_number of (int -> 'a)

let feature names =
  let find name = String.Map.find_opt name names in
  let parse text =
    match String.index_opt text '=' with
    | None -> (
        match find text with
        | Some (Plain value) -> Ok value
        | Some (With_number _) ->
            Error (`Msg (Format.asprintf "`-f%s` needs `=N`" text))
        | None -> Error (`Msg (Format.asprintf "unknown feature `%s`" text)))
    | Some at -> (
        let name = String.sub text 0 at in
        let number = String.sub text (at + 1) (String.length text - at - 1) in
        match (find name, int_of_string_opt number) with
        | Some (With_number make), Some n when n >= 0 -> Ok (make n)
        | Some (With_number _), _ ->
            Error
              (`Msg
                 (Format.asprintf "`-f%s` needs a number that is not negative"
                    name))
        | Some (Plain _), _ ->
            Error (`Msg (Format.asprintf "`-f%s` takes no value" name))
        | None, _ -> Error (`Msg (Format.asprintf "unknown feature `%s`" name)))
  in
  let print ppf _ = Format.pp_print_string ppf "FEATURE" in
  Arg.conv (parse, print)

let features names ~docv ~doc =
  let names = String.Map.of_list names in
  Arg.(value & opt_all (feature names) [] & info [ "f" ] ~docv ~doc)

let verify = "verify-intermediate-code"

let verify_doc =
  "`-fverify-intermediate-code` checks that the types in Core, which the \
   compiler makes of a module before it writes C, agree, and that its locals \
   are used correctly. It is for finding mistakes in the compiler."

let constexpr_steps = "constexpr-steps"

let constexpr_steps_doc =
  "`-fconstexpr-steps=N` lets the evaluation of a call of a `constexpr` \
   function take $(i,N) steps, and not 1048576. A step is a statement of the \
   Core that the function is lowered to, or a turn of a loop."

let constexpr_depth = "constexpr-depth"

let constexpr_depth_doc =
  "`-fconstexpr-depth=N` lets $(i,N) calls be nested in the evaluation of a \
   call of a `constexpr` function, and not 512."
