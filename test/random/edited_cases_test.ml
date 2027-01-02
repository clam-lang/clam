(* The programs of `test/cases` with one to three small mistakes in them, such as a
   person makes who is still writing:

     module type Shape {                    module type Shape {
         type Colour = enum { RED };            type Colour = enum { RED };
         Colour next(Colour c);       --->      Colour RED(Colour c);
     }                                      }
     module again : Shape = more;           module again : Shape = more;

   Whatever they are, the compiler and the language server have to say something
   about the program, and not raise an exception. What they say is not looked at.

   The edits of a case follow from its name, so that a new case does not change
   those of the others. *)

open Choice

type file = { name : string; text : string }
type case = { path : string; files : file list }

let is_source name =
  List.exists (fun suffix -> String.ends_with ~suffix name) [ ".clm"; ".clmi" ]

let read directory name =
  { name; text = Fs.read (Path.of_string (Filename.concat directory name)) }

(* A case is a file, or a directory of which `main.clm` is the root. *)
let case_at path =
  if Sys.is_directory path then
    Sys.readdir path |> Array.to_list |> List.sort String.compare
    |> List.filter is_source
    |> List.map (read path)
    |> fun files -> Some { path; files }
  else if String.ends_with ~suffix:".clm" path then
    let { text; _ } = read (Filename.dirname path) (Filename.basename path) in
    Some { path; files = [ { name = "main.clm"; text } ] }
  else None

let cases_in directory =
  Sys.readdir directory |> Array.to_list |> List.sort String.compare
  |> List.filter_map (fun name -> case_at (Filename.concat directory name))

module Edit = struct
  type word = { start : int; word : string }

  let is_letter = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false

  let words line =
    let length = String.length line in
    let rec stop i =
      if i < length && is_letter line.[i] then stop (i + 1) else i
    in
    let rec from start =
      if start >= length then []
      else if is_letter line.[start] then
        let stop = stop start in
        { start; word = String.slice ~start ~stop line } :: from stop
      else from (start + 1)
    in
    from 0

  let keywords =
    String.Set.of_list
      (String.split_on_char ' '
         "module type using int long char bool void return struct enum union \
          if else while for const extern static auto nullptr true false \
          include")

  let names line =
    List.filter
      (fun { word; _ } -> not (String.Set.mem word keywords))
      (words line)

  (* The line with [text] in the place of what is there from [start] to [stop]. *)
  let replaced line ~start ~stop text =
    String.take start line ^ text ^ String.drop stop line

  let rename random ~all_names line =
    match names line with
    | [] -> line
    | names ->
        let { start; word } = one_of random names in
        replaced line ~start
          ~stop:(start + String.length word)
          (one_of random all_names)

  let without_punctuation random line =
    let is_punctuation i = String.contains ";:{}()<>=,*" line.[i] in
    match
      List.filter is_punctuation (List.init (String.length line) Fun.id)
    with
    | [] -> line
    | places ->
        let start = one_of random places in
        replaced line ~start ~stop:(start + 1) ""

  (* Changes one line of [lines], or puts it elsewhere. A name becomes another of
     [all_names]. *)
  let one random ~all_names lines =
    (* A random file has a few lines. *)
    let count = (List.length [@alert "-slow_search"]) lines in
    let chosen = below random count and other = below random count in
    let line = (List.nth [@alert "-slow_search"]) lines in
    let remove = List.filteri (fun i _ -> i <> chosen) in
    let change f =
      List.mapi (fun i line -> if i = chosen then f line else line)
    in
    let insert_before place added lines =
      lines
      |> List.mapi (fun i line ->
          if i = place then [ added; line ] else [ line ])
      |> List.concat
    in
    let swap =
      List.mapi (fun i kept ->
          if i = chosen then line other
          else if i = other then line chosen
          else kept)
    in
    let edit =
      one_of random
        [
          remove;
          insert_before chosen (line chosen);
          (fun lines ->
            insert_before other (line chosen) (change (Fun.const "") lines));
          swap;
          change (without_punctuation random);
          change (without_punctuation random);
          change (rename random ~all_names);
          change (rename random ~all_names);
          change (rename random ~all_names);
        ]
    in
    edit lines

  let files random files =
    let all_names =
      List.concat_map
        (fun { text; _ } -> List.map (fun { word; _ } -> word) (names text))
        files
    in
    let edit files =
      let chosen = one_of random files in
      let edited =
        String.split_on_char '\n' chosen.text
        |> one random ~all_names |> String.concat "\n"
      in
      List.map
        (fun file ->
          if file == chosen then { file with text = edited } else file)
        files
    in
    let rec times n files =
      if n = 0 then files else times (n - 1) (edit files)
    in
    times (1 + below random 3) files
end

let raised f =
  match f () with () -> None | exception e -> Some (Printexc.to_string e)

let compiled { name; _ } =
  match Checked.lower name with
  | Error (Raised exception_) -> Some exception_
  | Ok _ | Error (Accepted | Rejected _) -> None

(* Asks the language server for all that it knows of some names of the file. *)
let edited_in_editor random ~names files { name; text } =
  let open Clam_lsp in
  let directory = Path.to_string (Fs.working_directory ()) in
  let open_file { name; text } : Client_files.open_file =
    let path = Filename.concat directory name in
    { uri = Linol.Lsp.Types.DocumentUri.of_path path; text }
  in
  let client_files = Client_files.make ~folders:[] (List.map open_file files) in
  let lines = Array.of_list (String.split_on_char '\n' text) in
  let doc =
    Document.analyse Utf8
      ~header_directories:C_compiler.(header_directories clang)
      ~header_cache:(C_headers.Cache.create ())
      ~interface_store:(Interface_artifact.Store.create ())
      ~client_files
      (open_file { name; text })
  in
  let workspace = Document.workspace doc in
  let ask () =
    let line = below random (Array.length lines) in
    match Edit.words lines.(line) with
    | [] -> ()
    | words ->
        let ({ start = character; _ } : Edit.word) = one_of random words in
        let position = Linol.Lsp.Types.Position.create ~line ~character in
        ignore
          (Hover.at workspace doc position : Linol.Lsp.Types.Hover.t option);
        List.iter
          (fun goal ->
            ignore
              (Definition.at goal workspace doc position
                : Linol.Lsp.Types.Location.t list))
          [ Semantic.Definition.Declaration; Definition ]
  in
  match doc.analysis with
  | Error failure -> Some failure
  | Ok _ -> raised (fun () -> List.iter ask (List.init names (Fun.const ())))

let print_program { path; files } what exception_ =
  Format.printf "%s, %s: %s@." path what exception_;
  List.iter (fun { name; text } -> Format.printf "--- %s@.%s@." name text) files

(* Compiles every file of [case] with the edits that have the number [number], and
   asks for [names] names of each. *)
let check ~names case number =
  let random = Random.State.make [| Hashtbl.hash case.path; number |] in
  let files = Edit.files random case.files in
  let report what exception_ =
    print_program { case with files } what exception_
  in
  let compile ({ name; _ } as file) =
    if String.ends_with ~suffix:".clm" name then
      Option.iter (report ("compiling " ^ name)) (compiled file)
  in
  let edit ({ name; _ } as file) =
    Option.iter
      (report ("editing " ^ name))
      (edited_in_editor random ~names files file)
  in
  Checked.in_new_directory (fun () ->
      List.iter (fun { name; text } -> Checked.write name text) files;
      List.iter compile files;
      List.iter edit files)

(* Clang takes far longer to read a C header than the compiler to do the rest. *)
let includes_c_header { files; _ } =
  let ends_like_header text =
    List.exists (fun suffix -> String.ends_with ~suffix text) [ ".h"; ".h>" ]
  in
  List.exists
    (fun { text; _ } ->
      List.exists ends_like_header (String.split_on_char '"' text))
    files

let%expect_test "an edited program raises no exception" =
  [ "resolve"; "types"; "run"; "codegen" ]
  |> List.concat_map (fun category ->
      cases_in (Filename.concat "../cases" category))
  |> List.filter (fun case -> not (includes_c_header case))
  |> List.iter (fun case -> List.iter (check ~names:3 case) [ 0; 1 ]);
  [%expect {||}]
