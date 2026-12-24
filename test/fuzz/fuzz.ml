(* Parses every file given with one change at a time: cut short at each token,
   and with each token left out, written twice, or swapped with the next. No
   input may make the parser raise or lose a token, or make a diagnostic fail
   to render. With [--cascades N] it
   also prints the changes that add N or more diagnostics, which is how to
   look for one mistake reported several times. *)

type outcome = Parsed of int | Raised of string | Lossy

let parse_and_render src tokens =
  let tree, diagnostics = Parser.parse_file tokens in
  List.iter
    (fun d -> ignore (Report.render ~color:false ~file:"fuzz" ~src d))
    diagnostics;
  (tree, diagnostics)

let check src =
  let { Lexer.tokens; _ } = Lexer.run src in
  match parse_and_render src tokens with
  | exception e -> Raised (Printexc.to_string e)
  | tree, diagnostics ->
      let expected =
        List.filter (fun (t : Token.t) -> t.kind <> Token.Eof) tokens
      in
      if Cst.Tokens.of_tree tree = expected then
        Parsed (List.length diagnostics)
      else Lossy

let text src (t : Token.t) = Source.Span.text src t.span
let upto src (t : Token.t) = String.take t.span.start src
let from src (t : Token.t) = String.drop t.span.stop src

let rec pairs = function
  | a :: (b :: _ as rest) -> (a, b) :: pairs rest
  | [ _ ] | [] -> []

let mutations src =
  let tokens =
    List.filter
      (fun (t : Token.t) -> t.kind <> Token.Eof)
      (Lexer.run src).tokens
  in
  let each kind f = List.map (fun t -> (kind, t, f t)) tokens in
  each "prefix" (upto src)
  @ each "delete" (fun t -> Format.asprintf "%s%s" (upto src t) (from src t))
  @ each "duplicate" (fun t ->
      Format.asprintf "%s%s %s%s" (upto src t) (text src t) (text src t)
        (from src t))
  @ List.map
      (fun ((a : Token.t), (b : Token.t)) ->
        ( "swap",
          a,
          Format.asprintf "%s%s%s%s%s" (upto src a) (text src b)
            (String.slice ~start:a.span.stop ~stop:b.span.start src)
            (text src a) (from src b) ))
      (pairs tokens)

let read file = In_channel.with_open_bin file In_channel.input_all

let run args =
  let cascades, files =
    match args with
    | "--cascades" :: n :: files -> (Some (int_of_string n), files)
    | files -> (None, files)
  in
  let inputs = ref 0 and failures = ref 0 in
  let fail file kind (t : Token.t) what =
    incr failures;
    Format.printf "%s: %s at %d:%d: %s@." file kind t.line (t.col + 1) what
  in
  files
  |> List.iter (fun file ->
      let src = read file in
      let base = match check src with Parsed n -> n | Raised _ | Lossy -> 0 in
      mutations src
      |> List.iter (fun (kind, t, mutated) ->
          incr inputs;
          match (check mutated, cascades) with
          | Raised e, _ -> fail file kind t (Format.asprintf "raised %s" e)
          | Lossy, _ -> fail file kind t "lost tokens"
          | Parsed n, Some limit when n - base >= limit ->
              Format.printf "%s: %s at %d:%d: %d diagnostics more@." file kind
                t.line (t.col + 1) (n - base)
          | Parsed _, (Some _ | None) -> ()));
  Format.printf "%d files, %d inputs, %d failed@." (List.length files) !inputs
    !failures;
  if !failures > 0 then exit 1

(* [--digest] prints for each file a digest of every tree and diagnostic its
   changes give, to check that a change to the parser changed no result. *)
let digest files =
  files
  |> List.iter @@ fun file ->
     let result (_, _, mutated) =
       let tree, diagnostics = Parser.parse_file (Lexer.run mutated).tokens in
       Cst.Dump.to_string tree
       :: List.map (fun (d : Source.Diagnostic.t) -> d.message) diagnostics
     in
     let digest =
       read file |> mutations |> List.concat_map result |> String.concat "\n"
       |> Digest.string |> Digest.to_hex
     in
     Format.printf "%s %s@." digest file

(* [--show KIND LINE COL FILE] prints the changed text, to look at one. *)
let show kind line col file =
  read file |> mutations
  |> List.iter (fun (k, (t : Token.t), mutated) ->
      if k = kind && t.line = line && t.col + 1 = col then print_string mutated)

let () =
  match Sys.args with
  | [ "--show"; kind; line; col; file ] ->
      show kind (int_of_string line) (int_of_string col) file
  | "--digest" :: files -> digest files
  | args -> run args
