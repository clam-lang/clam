open Machinery

let state src = make (Lexer.run src).tokens

(* Each opening bracket of a text, with the position of what closes it. *)
let closings src =
  let st = state src in
  (Lexer.run src).tokens
  |> List.iteri (fun position (t : Token.t) ->
      match (t.kind, closing st position) with
      | (Token.LParen | LBracket | LBrace), Some close ->
          Format.printf "%a at %d closes at %d@." pp_described t.kind position
            close
      | (Token.LParen | LBracket | LBrace), None ->
          Format.printf "%a at %d is not closed@." pp_described t.kind position
      | _ -> ());
  print_newline ()

let%expect_test "a closing bracket closes the nearest open bracket of its kind"
    =
  List.iter closings [ "( [ ] { } )"; "( [ )"; "{ ( [ } ] )"; ") ( ]"; "[[a]]" ];
  [%expect
    {|
    `(` at 0 closes at 5
    `[` at 1 closes at 2
    `{` at 3 closes at 4

    `(` at 0 closes at 2
    `[` at 1 is not closed

    `{` at 0 closes at 3
    `(` at 1 is not closed
    `[` at 2 is not closed

    `(` at 1 is not closed

    `[` at 0 closes at 4
    `[` at 1 closes at 3
    |}]

(* How many more times the next token can be looked at. *)
let looks_left st =
  let rec go n =
    match nth st 0 with _ -> go (n + 1) | exception Stuck _ -> n
  in
  go 0

let%expect_test "looking at a position burns no fuel" =
  let st = state "a b c" in
  for position = 0 to 1000 do
    ignore (kind_at st position)
  done;
  Format.printf "%d looks left, and past the end is %a@." (looks_left st)
    pp_described (kind_at st 1000);
  [%expect {| 256 looks left, and past the end is the end of the file |}]
