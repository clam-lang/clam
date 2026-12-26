(* What a case does with its file. *)
type t = Parse | Resolve | Check | Lower | Compile | Run

let to_string = function
  | Parse -> "parse"
  | Resolve -> "resolve"
  | Check -> "check"
  | Lower -> "lower"
  | Compile -> "compile"
  | Run -> "run"

let of_string text =
  match
    [ Parse; Resolve; Check; Lower; Compile; Run ]
    |> List.find_opt (fun command -> String.equal (to_string command) text)
  with
  | Some command -> command
  | None -> invalid_arg (Format.asprintf "`%s` is not a command" text)
