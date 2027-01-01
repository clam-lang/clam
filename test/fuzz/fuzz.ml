(* Parses every file given with one change at a time: cut short at each token,
   and with each token left out, written twice, or swapped with the next. No
   input may make the parser raise or lose a token, or make a diagnostic fail
   to render. With [--cascades N] it
   also prints the changes that add N or more diagnostics, which is how to
   look for one mistake reported several times. *)

type outcome = Parsed of int | Raised of string | Lossy

let parse_and_render src tokens =
  let tree, diagnostics = Parser.parse_file tokens in
  let file = Report.file ~name:(Path.of_string "fuzz") src in
  diagnostics |> List.iter (fun d -> ignore (Report.render file d));
  (tree, diagnostics)

let check src =
  let { Lexer.tokens; _ } = Lexer.run src in
  match parse_and_render src tokens with
  | exception e -> Raised (Printexc.to_string e)
  | tree, diagnostics ->
      (* Counted once for each input. *)
      if Cst.Tokens.lossless tokens tree then
        Parsed ((List.length [@alert "-slow_search"]) diagnostics)
      else Lossy

let text src (t : Token.t) = Source.Span.text src t.span
let upto src (t : Token.t) = String.take (Source.Offset.to_int t.span.start) src
let from src (t : Token.t) = String.drop (Source.Offset.to_int t.span.stop) src

let rec pairs = function
  | a :: (b :: _ as rest) -> (a, b) :: pairs rest
  | [ _ ] | [] -> []

type change = Prefix | Delete | Duplicate | Swap

let change_name = function
  | Prefix -> "prefix"
  | Delete -> "delete"
  | Duplicate -> "duplicate"
  | Swap -> "swap"

let pp_change ppf change = Format.pp_print_string ppf (change_name change)

let change_of_name name =
  match
    List.find_opt
      (fun c -> change_name c = name)
      [ Prefix; Delete; Duplicate; Swap ]
  with
  | Some change -> change
  | None -> invalid_arg (Format.asprintf "fuzz: no change is called %s" name)

(* A source text with one change made at a token. *)
type mutation = { change : change; at : Token.t; text : string }

let mutations src =
  let tokens =
    List.filter
      (fun (t : Token.t) -> t.kind <> Token.Eof)
      (Lexer.run src).tokens
  in
  let each change f = List.map (fun at -> { change; at; text = f at }) tokens in
  let swap ((a : Token.t), (b : Token.t)) =
    let text =
      Format.asprintf "%s%s%s%s%s" (upto src a) (text src b)
        (Source.Span.text src (Source.Span.make a.span.stop b.span.start))
        (text src a) (from src b)
    in
    { change = Swap; at = a; text }
  in
  each Prefix (upto src)
  @ each Delete (fun t -> Format.asprintf "%s%s" (upto src t) (from src t))
  @ each Duplicate (fun t ->
      Format.asprintf "%s%s %s%s" (upto src t) (text src t) (text src t)
        (from src t))
  @ List.map swap (pairs tokens)

let read file = In_channel.with_open_bin file In_channel.input_all

let run args =
  let cascades, files =
    match args with
    | "--cascades" :: n :: files -> (Some (int_of_string n), files)
    | files -> (None, files)
  in
  let inputs = ref 0 and failures = ref 0 in
  let fail file { change; at; text = _ } what =
    incr failures;
    Format.printf "%s: %a at %d:%d: %s@." file pp_change change at.line
      (at.col + 1) what
  in
  files
  |> List.iter (fun file ->
      let src = read file in
      let base = match check src with Parsed n -> n | Raised _ | Lossy -> 0 in
      mutations src
      |> List.iter (fun mutation ->
          incr inputs;
          match (check mutation.text, cascades) with
          | Raised e, _ -> fail file mutation (Format.asprintf "raised %s" e)
          | Lossy, _ -> fail file mutation "lost tokens"
          | Parsed n, Some limit when n - base >= limit ->
              Format.printf "%s: %a at %d:%d: %d diagnostics more@." file
                pp_change mutation.change mutation.at.line (mutation.at.col + 1)
                (n - base)
          | Parsed _, (Some _ | None) -> ()));
  (* Counted once, to be printed. *)
  Format.printf "%d files, %d inputs, %d failed@."
    ((List.length [@alert "-slow_search"]) files)
    !inputs !failures;
  if !failures > 0 then exit 1

(* [--digest] prints for each file a digest of every tree and diagnostic its
   changes give, to check that a change to the parser changed no result. *)
let digest files =
  files
  |> List.iter @@ fun file ->
     let result { text; change = _; at = _ } =
       let tree, diagnostics = Parser.parse_file (Lexer.run text).tokens in
       Cst.Dump.to_string tree
       :: List.map (fun (d : Source.Diagnostic.t) -> d.message) diagnostics
     in
     let digest =
       read file |> mutations |> List.concat_map result |> String.concat "\n"
       |> Digest.string |> Digest.to_hex
     in
     Format.printf "%s %s@." digest file

(* [--show KIND LINE COL FILE] prints the changed text, to look at one. *)
let show wanted line col file =
  read file |> mutations
  |> List.iter (fun { change; at; text } ->
      if change = wanted && at.line = line && at.col + 1 = col then
        print_string text)

let () =
  match Sys.args with
  | [ "--show"; kind; line; col; file ] ->
      show (change_of_name kind) (int_of_string line) (int_of_string col) file
  | "--digest" :: files -> digest files
  | args -> run args
