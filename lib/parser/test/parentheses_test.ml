(* Parentheses around an operand change nothing. So a random expression is written
   twice, with those that it needs and with more of them, and both have to be read
   as the same tree, once the parentheses are left out of it:

     a * b * f(c)
     (a * ((b)) * (f((c))))

   The names are never said to be variables. Each of these texts can also begin
   like a type, as `(a * (b))` does, which a function type can be written as. *)

type expr =
  | Name of string
  | Prefix of string * expr
  | Binary of expr * string * expr
  | Call of expr * expr list
  | Index of expr * expr
  | Member of expr
  | Conditional of expr * expr * expr

(* As in C, the higher ones bind tighter. Comparisons can't be chained, so the
   operands of one are of a higher level on both sides. *)
let level = function
  | Conditional _ -> 0
  | Binary (_, ("<" | ">"), _) -> 1
  | Binary (_, ("+" | "-"), _) -> 2
  | Binary (_, _, _) -> 3
  | Prefix _ -> 4
  | Name _ | Call _ | Index _ | Member _ -> 5

let rec write ~extra least expr =
  let write_at = write ~extra in
  let text =
    match expr with
    | Name name -> name
    | Prefix (operator, operand) -> operator ^ write_at 5 operand
    | Binary (left, operator, right) ->
        let own = level expr in
        let least = if own = 1 then 2 else own in
        Format.asprintf "%s %s %s" (write_at least left) operator
          (write_at (own + 1) right)
    | Call (called, args) ->
        List.map (write_at 0) args
        |> String.concat ", "
        |> Format.asprintf "%s(%s)" (write_at 5 called)
    | Index (array, index) ->
        Format.asprintf "%s[%s]" (write_at 5 array) (write_at 0 index)
    | Member value -> write_at 5 value ^ ".m"
    | Conditional (condition, yes, no) ->
        Format.asprintf "%s ? %s : %s" (write_at 1 condition) (write_at 0 yes)
          (write_at 0 no)
  in
  let needed = if level expr < least then 1 else 0 in
  let parens = needed + extra () in
  String.make parens '(' ^ text ^ String.make parens ')'

let one_of random choices =
  List.to_seq choices |> Array.of_seq |> fun choices ->
  choices.(Random.State.int random (Array.length choices))

let rec expr random depth =
  let inside () = expr random (depth - 1) in
  if depth = 0 then Name (one_of random [ "a"; "b"; "c" ])
  else
    match Random.State.int random 12 with
    | 0 -> inside ()
    | 1 -> Prefix (one_of random [ "-"; "*"; "&"; "!"; "~" ], inside ())
    | 2 | 3 | 4 | 5 -> Binary (inside (), "*", inside ())
    | 6 | 7 ->
        Binary (inside (), one_of random [ "<"; ">"; "+"; "-"; "/" ], inside ())
    | 8 -> Call (inside (), [ inside () ])
    | 9 -> Call (inside (), [ inside (); inside () ])
    | 10 -> Index (inside (), inside ())
    | _ ->
        one_of random
          [ Member (inside ()); Conditional (inside (), inside (), inside ()) ]

(* What the parser reads, without the parentheses around operands. *)
let rec without_parens (tree : Cst.t) : Cst.t =
  let trees =
    List.filter_map
      (function Cst.Tree tree -> Some tree | Token _ -> None)
      tree.children
  in
  match (tree.kind, trees) with
  | EParen, [ inside ] -> without_parens inside
  | _ ->
      let child : Cst.child -> Cst.child = function
        | Tree tree -> Tree (without_parens tree)
        | Token _ as token -> token
      in
      { tree with children = List.map child tree.children }

let read text =
  let { Lexer.tokens; diagnostics = _; comments = _ } = Lexer.run text in
  let tree, diagnostics = Parser.parse_file tokens in
  (Cst.Dump.to_string (without_parens tree), diagnostics)

(* Where an expression can be, for some of them one that is not in
   parentheses. *)
let places : (string -> string) list =
  [
    Format.asprintf "int x = %s;";
    Format.asprintf "int x = 2 * (%s);";
    Format.asprintf "int x = f((%s), 1);";
    Format.asprintf "int x = sizeof(-(%s));";
    Format.asprintf "void f() { return (%s) - 1; }";
    Format.asprintf "void f() { if ((%s) > 0) {} }";
    Format.asprintf "void f() { x = (%s) * 2; }";
  ]

let%expect_test "parentheses around operands change nothing" =
  let same = ref 0 in
  for seed = 1 to 3000 do
    let random = Random.State.make [| seed |] in
    let expr = expr random 3 in
    let place = one_of random places in
    let extra () = one_of random [ 0; 0; 1; 2 ] in
    let plain = place (write ~extra:(Fun.const 0) 0 expr) in
    let more = place (write ~extra 0 expr) in
    match (read plain, read more) with
    | (a, []), (b, []) when String.equal a b -> incr same
    | (_, []), (_, []) -> Format.printf "another tree:@.%s@.%s@." plain more
    | (_, errors), (_, more_errors) ->
        Format.printf "%s@.%s@." plain more;
        List.iter
          (fun d -> Format.printf "  %s@." (Source.Diagnostic.to_string d))
          (errors @ more_errors)
  done;
  Format.printf "%d are read as the same@." !same;
  [%expect {| 3000 are read as the same |}]
