(* Formats every file of Clam under the directories given, and checks what has to
   hold for any program:

   - the result has the same tree, so also the same tokens
   - formatting it again changes nothing
   - no line ends in white space
   - the lines of the source do not matter: with each token on a line of its own
     the result is the same, but for empty lines and in a file with comments
   - a comment can be anywhere: with one after every third token, the first two
     hold as well

   That the comments stay is checked by [Formatter] itself. A file with a syntax
   error is left out, as it is not formatted.

   Every file also has to be formatted already, with the options that
   `clam-fmt` takes for it. One that starts with
   `// clam-fmt: off` is left out. A comment for clam-fmt that is wrong is a
   problem.

   It prints what is wrong, and exits with 1 if there is anything. *)

let rec files path =
  let name = Path.to_string path in
  if Sys.is_directory name then
    Sys.readdir name |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun file -> files (Path.( / ) path file))
  else
    match Path.extension path with
    | Some ("clm" | "clmi") -> [ path ]
    | Some _ | None -> []

let tree source =
  let tree, _ = Parser.parse_file (Lexer.run source).tokens in
  Cst.Dump.to_string tree

let ends_in_space line =
  String.ends_with ~suffix:" " line || String.ends_with ~suffix:"\t" line

let problems (format : string -> Formatter.outcome) source formatted =
  [
    ("the tree is another one", tree source <> tree formatted);
    ("formatting it again changes it", format formatted <> Formatted formatted);
    ( "a line ends in white space",
      String.split_on_char '\n' formatted |> List.exists ends_in_space );
  ]
  |> List.filter_map (fun (problem, found) ->
      if found then Some problem else None)

(* The tokens of [source] with what [between] gives after each. It gives [None]
   for what has to stay as it is: a token that is joined to the next. *)
let respaced source between =
  let lexed = Lexer.run source in
  let rec go i : Token.t list -> string list = function
    | token :: (next :: _ as rest) ->
        let space =
          match next.spacing with Joined -> "" | Spaced -> between i
        in
        Source.Span.text source token.span :: space :: go (i + 1) rest
    | [ _ ] | [] -> []
  in
  String.concat "" (go 0 lexed.tokens)

let without_empty_lines text =
  String.split_on_char '\n' text |> List.filter (fun line -> line <> "")

let same_layout (format : string -> Formatter.outcome) source formatted =
  (Lexer.run source).comments <> []
  ||
  match format (respaced source (fun _ -> "\n")) with
  | Formatted other -> without_empty_lines other = without_empty_lines formatted
  | Turned_off | Wrong_comment _ | Invalid _ -> false

let line_problems format source formatted =
  if same_layout format source formatted then []
  else [ "the lines of the source matter" ]

(* Comments of each kind, in turn, at every third place from [start]. *)
let with_comments source ~start =
  respaced source (fun i ->
      if i mod 3 <> start then " "
      else
        match i / 3 mod 4 with
        | 0 -> " // end\n"
        | 1 -> " /* in */ "
        | 2 -> "\n// own\n"
        | _ -> "\n\n/* own */\n")

let comment_problems (format : string -> Formatter.outcome) source =
  [ 0; 1; 2 ]
  |> List.concat_map (fun start ->
      let source = with_comments source ~start in
      match format source with
      | Formatted formatted ->
          problems format source formatted
          |> List.map (Format.asprintf "with comments from %d: %s" start)
      | Turned_off | Wrong_comment _ | Invalid _ ->
          [ "with comments it has an error" ])

let problems_of_file (format : string -> Formatter.outcome) source =
  match format source with
  | Turned_off | Invalid _ -> []
  | Wrong_comment _ -> [ "a wrong comment: run `clam-fmt` on it" ]
  | Formatted formatted ->
      (if source = formatted then []
       else [ "not formatted: run `clam-fmt` on it" ])
      @ problems format source formatted
      @ line_problems format source formatted
      @ comment_problems format source

(* [check path] checks the file at [path] with the options that `clam-fmt` takes
   for it. *)
let check path =
  match
    let options = Formatter.Options.for_file path in
    problems_of_file (Formatter.format options) (Fs.read path)
  with
  | problems -> problems
  | exception e -> [ Printexc.to_string e ]

let () =
  let found =
    Sys.argv |> Array.to_list |> List.tl
    |> List.concat_map (fun root -> files (Path.of_string root))
    |> List.concat_map (fun path ->
        check path |> List.map (Format.asprintf "%a: %s" Path.pp path))
  in
  List.iter print_endline found;
  if found <> [] then exit 1
