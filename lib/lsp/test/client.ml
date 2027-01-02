(* A client that sends its messages in a file and reads the replies from
   another. *)

module Json = Yojson.Safe
module Get = Yojson.Safe.Util

let message fields = `Assoc (("jsonrpc", `String "2.0") :: fields)

let request id method_ params =
  message
    [ ("id", `Int id); ("method", `String method_); ("params", `Assoc params) ]

let notification method_ params =
  message [ ("method", `String method_); ("params", `Assoc params) ]

let frame json =
  let body = Json.to_string json in
  Format.asprintf "Content-Length: %d\r\n\r\n%s" (String.length body) body

let read_frame channel =
  In_channel.input_line channel
  |> Option.map (fun header ->
      let length = Scanf.sscanf header "Content-Length: %d" Fun.id in
      ignore (In_channel.input_line channel);
      Json.from_string (really_input_string channel length))

let rec frames channel =
  match read_frame channel with
  | None -> []
  | Some json -> json :: frames channel

let in_directory f = Fs.with_temporary_directory ~prefix:"clam-lsp" f

(* How the client counts the characters of a position: in UTF-16 code units,
   which every server has, or in bytes, if it offers UTF-8 and the server
   takes it. *)
type encoding = Utf_16 | Utf_8

let capabilities_of = function
  | Utf_16 -> `Assoc []
  | Utf_8 ->
      `Assoc
        [
          ( "general",
            `Assoc [ ("positionEncodings", `List [ `String "utf-8" ]) ] );
        ]

let root_uri directory =
  ("rootUri", `String ("file://" ^ Path.to_string directory))

let replies ?(capabilities = `Assoc []) directory messages =
  let input = Path.(directory / "input") in
  let output = Path.(directory / "output") in
  let initialize =
    request 0 "initialize"
      [ ("capabilities", capabilities); root_uri directory ]
  in
  initialize :: messages |> List.map frame |> String.concat "" |> Fs.write input;
  In_channel.with_open_bin (Path.to_string input) (fun ic ->
      Out_channel.with_open_bin (Path.to_string output) (fun oc ->
          Clam_lsp.Server.run
            ~input:(Unix.descr_of_in_channel ic)
            ~output:(Unix.descr_of_out_channel oc)));
  In_channel.with_open_bin (Path.to_string output) frames

let path_in directory name = Path.join directory (Path.of_string name)

let uri directory name =
  `String ("file://" ^ Path.to_string (path_in directory name))

(* The UTF-16 code units of a character, as the protocol counts them. *)
let utf_16_units decoded =
  Uchar.utf_16_byte_length (Uchar.utf_decode_uchar decoded) / 2

let utf_16_length text =
  let rec count from units =
    if from >= String.length text then units
    else
      let decoded = String.get_utf_8_uchar text from in
      count
        (from + Uchar.utf_decode_length decoded)
        (units + utf_16_units decoded)
  in
  count 0 0

let characters ~encoding text =
  match encoding with
  | Utf_16 -> utf_16_length text
  | Utf_8 -> String.length text

(* The line and the character of [offset] in [source], from 0, as the protocol
   has them. *)
let protocol_position ~encoding source offset =
  let { Source.Lines.line; column } =
    Source.Lines.position
      (Source.Lines.of_text source)
      (Source.Offset.of_int offset)
  in
  let line_start = offset - (column - 1) in
  `Assoc
    [
      ("line", `Int (line - 1));
      ( "character",
        `Int
          (characters ~encoding
             (String.sub source line_start (offset - line_start))) );
    ]

(* The offset in [source] of a position of the protocol, whose character
   counts as [encoding] says. *)
let offset_of_position ~encoding source json =
  let line = Get.to_int (Get.member "line" json) in
  let character = Get.to_int (Get.member "character" json) in
  let line_start =
    match Source.Lines.start (Source.Lines.of_text source) (line + 1) with
    | Some start -> Source.Offset.to_int start
    | None -> failwith "a position past the end of the file"
  in
  let rec walk offset units =
    if units >= character then offset
    else
      let decoded = String.get_utf_8_uchar source offset in
      let length = Uchar.utf_decode_length decoded in
      walk (offset + length)
        (units
        + match encoding with Utf_16 -> utf_16_units decoded | Utf_8 -> length)
  in
  Source.Offset.of_int (walk line_start 0)

let span_of_range ~encoding source json =
  Source.Span.make
    (offset_of_position ~encoding source (Get.member "start" json))
    (offset_of_position ~encoding source (Get.member "end" json))

(* The folders of the workspace at the paths [names] from [directory], in place
   of the [root_uri]. *)
let workspace_folders directory names =
  ( "workspaceFolders",
    `List
      (List.map
         (fun name ->
           `Assoc [ ("uri", uri directory name); ("name", `String name) ])
         names) )

let text_document directory name =
  ("textDocument", `Assoc [ ("uri", uri directory name) ])

let did_open directory (name, text) =
  notification "textDocument/didOpen"
    [
      ( "textDocument",
        `Assoc
          [
            ("uri", uri directory name);
            ("languageId", `String "clam");
            ("version", `Int 1);
            ("text", `String text);
          ] );
    ]

let did_change directory (name, text) =
  notification "textDocument/didChange"
    [
      ( "textDocument",
        `Assoc [ ("uri", uri directory name); ("version", `Int 2) ] );
      ("contentChanges", `List [ `Assoc [ ("text", `String text) ] ]);
    ]

let base json =
  match Path.file_name (Path.of_string (Get.to_string json)) with
  | Some name -> name
  | None -> failwith "a URI with no file name"

let show_range json =
  let point name =
    let point = Get.member name json in
    Format.asprintf "%d:%d"
      (Get.to_int (Get.member "line" point) + 1)
      (Get.to_int (Get.member "character" point) + 1)
  in
  point "start" ^ "-" ^ point "end"

(* With the paths in the message from the directory, which differs each
   time. *)
let show_diagnostic directory json =
  Format.printf "  %s %s@."
    (show_range (Get.member "range" json))
    (Get.to_string (Get.member "message" json)
    |> String.replace_all ~sub:(Path.to_string directory ^ "/") ~by:""
    |> String.split_on_char '\n' |> String.concat " | ")

(* The diagnostics that the server published last for each file, by the name
   of the file. How many it publishes before those, and in which order, depends
   on how fast it checks. *)
let show_latest_published directory replies =
  let add latest reply =
    match Get.member "method" reply with
    | `String "textDocument/publishDiagnostics" ->
        let params = Get.member "params" reply in
        String.Map.add (base (Get.member "uri" params)) params latest
    | _ -> latest
  in
  List.fold_left add String.Map.empty replies
  |> String.Map.iter (fun name params ->
      Format.printf "%s:@." name;
      List.iter
        (show_diagnostic directory)
        (Get.to_list (Get.member "diagnostics" params)))

(* Print the diagnostics that files get when they are opened, and then changed. *)
let diagnostics ?(changes = []) files =
  in_directory @@ fun directory ->
  List.map (did_open directory) files @ List.map (did_change directory) changes
  |> replies directory
  |> show_latest_published directory

let save directory (name, text) =
  let path = path_in directory name in
  Option.iter Fs.make_directory (Path.parent path);
  Fs.write path text

(* A tab is shown as <TAB>, so that the expected output shows it. *)
let show_edit json =
  Format.printf "%s:@.%s"
    (show_range (Get.member "range" json))
    (Get.to_string (Get.member "newText" json)
    |> String.split_on_char '\t' |> String.concat "<TAB>")

(* Open files and print the reply to a request to format the file [name], with
   the editor's options [tab_size] and [insert_spaces]. Those that are [saved]
   are only on disk, as an `.editorconfig`, and those that are [unreadable]
   cannot be read. *)
let formatting ?(saved = []) ?(unreadable = []) ?(tab_size = 4)
    ?(insert_spaces = true) files name =
  in_directory @@ fun directory ->
  List.iter (save directory) saved;
  List.iter
    (fun name -> Unix.chmod (Path.to_string (path_in directory name)) 0)
    unreadable;
  let format =
    request 1 "textDocument/formatting"
      [
        ("textDocument", `Assoc [ ("uri", uri directory name) ]);
        ( "options",
          `Assoc
            [
              ("tabSize", `Int tab_size); ("insertSpaces", `Bool insert_spaces);
            ] );
      ]
  in
  let replies =
    List.map (did_open directory) files @ [ format ] |> replies directory
  in
  let reply = List.find (fun reply -> Get.member "id" reply = `Int 1) replies in
  match (Get.member "result" reply, Get.member "error" reply) with
  | `List [], _ -> print_endline "no edits"
  | `List edits, _ -> List.iter show_edit edits
  | `Null, `Null -> print_endline "nothing"
  | _, error ->
      Format.printf "error %d: %s@."
        (Get.to_int (Get.member "code" error))
        (Get.to_string (Get.member "message" error)
        |> String.replace_all ~sub:(Path.to_string directory ^ "/") ~by:"")

(* Print what the server says it can do with [key], when it starts for a
   client with [capabilities]. *)
let capability ?capabilities key =
  in_directory @@ fun directory ->
  let reply =
    replies ?capabilities directory []
    |> List.find (fun reply -> Get.member "id" reply = `Int 0)
  in
  Get.member "result" reply |> Get.member "capabilities" |> Get.member key
  |> Json.to_string |> print_endline

let watching_files =
  let supported = `Assoc [ ("dynamicRegistration", `Bool true) ] in
  `Assoc [ ("workspace", `Assoc [ ("didChangeWatchedFiles", supported) ]) ]

(* As the protocol numbers them. *)
type disk_change = Created | Changed | Deleted

type session = {
  directory : Path.t;
  capabilities : Json.t;  (** what the server says that it can do *)
  send : Json.t -> unit;
  received : String.Set.t -> Json.t list;
      (** what the server has sent since the last time, once it has checked the
          files of the set *)
  answer_of : string -> (string * Json.t) list -> (Json.t, Json.t) result;
      (** the result of a request, with its method and its params, or the error.
          What the server sends before it is dropped. *)
  mutable open_files : String.Set.t;
  mutable on_disk : disk_change String.Map.t;
      (** what happened to each file since the last [changed_on_disk] *)
}

module Ids = Set.Make (Int)

(* Serve a client that can wait for the server between two messages. The
   workspace has the [folders], by their paths from the directory of the
   session, or else that directory. *)
let session ?(capabilities = `Assoc []) ?folders f =
  in_directory @@ fun directory ->
  let from_client, to_server = Unix.pipe ~cloexec:true () in
  let from_server, to_client = Unix.pipe ~cloexec:true () in
  let serve () =
    let ic = Unix.in_channel_of_descr from_client in
    let oc = Unix.out_channel_of_descr to_client in
    Fun.protect
      ~finally:(fun () ->
        In_channel.close ic;
        Out_channel.close oc)
      (fun () ->
        Clam_lsp.Server.run
          ~input:(Unix.descr_of_in_channel ic)
          ~output:(Unix.descr_of_out_channel oc))
  in
  let server = Thread.create serve () in
  let ic = Unix.in_channel_of_descr from_server in
  let oc = Unix.out_channel_of_descr to_server in
  let send json =
    output_string oc (frame json);
    flush oc
  in
  let rec until_replies ids =
    if Ids.is_empty ids then []
    else
      match read_frame ic with
      | None -> failwith "the server ended"
      | Some reply -> (
          match Get.member "id" reply with
          | `Int id when Ids.mem id ids -> until_replies (Ids.remove id ids)
          | _ -> reply :: until_replies ids)
  in
  let requests = ref 0 in
  let request method_ params =
    decr requests;
    send (request !requests method_ params);
    !requests
  in
  let answer_of method_ params =
    let id = request method_ params in
    let rec answer () =
      match read_frame ic with
      | None -> failwith "the server ended"
      | Some reply -> (
          match (Get.member "id" reply, Get.member "error" reply) with
          | `Int reply_id, `Null when reply_id = id ->
              Ok (Get.member "result" reply)
          | `Int reply_id, error when reply_id = id -> Error error
          | _ -> answer ())
    in
    answer ()
  in
  (* A request about an open file is answered once the file is up to date with
     the changes before it, so the replies to one about each open file come
     after the diagnostics of the changes before them. One about a file that
     is not open is answered at once, after what the server sent as it read
     the messages before it. *)
  let received open_files =
    let hover name =
      request "textDocument/hover"
        [
          ("textDocument", `Assoc [ ("uri", uri directory name) ]);
          ("position", `Assoc [ ("line", `Int 0); ("character", `Int 0) ]);
        ]
    in
    String.Set.elements open_files
    |> List.map hover |> Ids.of_list
    |> Ids.add (hover "none.clm")
    |> until_replies
  in
  let workspace =
    match folders with
    | Some names -> workspace_folders directory names
    | None -> root_uri directory
  in
  Fun.protect
    ~finally:(fun () ->
      Out_channel.close oc;
      Thread.join server;
      In_channel.close ic)
    (fun () ->
      let server_capabilities =
        match
          answer_of "initialize" [ ("capabilities", capabilities); workspace ]
        with
        | Ok answer -> Get.member "capabilities" answer
        | Error error -> failwith (Json.to_string error)
      in
      send (notification "initialized" []);
      f
        {
          directory;
          capabilities = server_capabilities;
          send;
          received;
          answer_of;
          open_files = String.Set.empty;
          on_disk = String.Map.empty;
        })

let show_watched reply =
  match Get.member "method" reply with
  | `String "client/registerCapability" ->
      Get.member "params" reply |> Get.member "registrations" |> Get.to_list
      |> List.iter (fun registration ->
          Format.printf "%s %s@."
            (Get.to_string (Get.member "method" registration))
            (Json.to_string (Get.member "registerOptions" registration)))
  | _ -> ()

let show_received { directory; received; open_files; _ } =
  received open_files |> show_latest_published directory

let open_file session ((name, _) as file) =
  session.open_files <- String.Set.add name session.open_files;
  session.send (did_open session.directory file)

let note_on_disk session name change =
  session.on_disk <- String.Map.add name change session.on_disk

let change_file session file = session.send (did_change session.directory file)

let save_file session ((name, _) as file) =
  let change : disk_change =
    match String.Map.find_opt name session.on_disk with
    | Some Created -> Created
    | Some (Changed | Deleted) | None ->
        if Fs.exists (path_in session.directory name) then Changed else Created
  in
  save session.directory file;
  note_on_disk session name change

let remove_file session name =
  Fs.remove (path_in session.directory name);
  note_on_disk session name Deleted

(* Say that files have changed on disk, as what [save_file] and [remove_file]
   did to them, or as changed. *)
let changed_on_disk session names =
  let number : disk_change -> int = function
    | Created -> 1
    | Changed -> 2
    | Deleted -> 3
  in
  let change name =
    let happened =
      String.Map.find_opt name session.on_disk |> Option.value ~default:Changed
    in
    session.on_disk <- String.Map.remove name session.on_disk;
    `Assoc
      [ ("uri", uri session.directory name); ("type", `Int (number happened)) ]
  in
  session.send
    (notification "workspace/didChangeWatchedFiles"
       [ ("changes", `List (List.map change names)) ])

(* The path of the file at [uri], from [directory]. *)
let path_of_uri directory uri =
  let start = Format.asprintf "file://%a/" Path.pp directory in
  Path.of_string (String.replace_all ~sub:start ~by:"" (Get.to_string uri))

(* The diagnostics that the server published last for each file, with their
   spans in [text_of] the file. *)
let published_diagnostics ~encoding directory text_of replies =
  let add latest reply =
    match Get.member "method" reply with
    | `String "textDocument/publishDiagnostics" ->
        let params = Get.member "params" reply in
        Path.Map.add
          (path_of_uri directory (Get.member "uri" params))
          params latest
    | _ -> latest
  in
  List.fold_left add Path.Map.empty replies
  |> Path.Map.bindings
  |> List.concat_map (fun (path, params) ->
      Get.member "diagnostics" params
      |> Get.to_list
      |> List.map (fun json : Test_fixture.Name_checks.diagnostic ->
          {
            place =
              {
                path;
                span =
                  span_of_range ~encoding (text_of path)
                    (Get.member "range" json);
              };
            severity =
              (match Get.to_int (Get.member "severity" json) with
              | 1 -> Error
              | _ -> Warning);
            message = Get.to_string (Get.member "message" json);
          }))

(* The requests about names that [check] sends. [Implementation] is checked
   against the same labels as [Definition], as the server answers it in the
   same way. *)
type query =
  | Hover
  | Declaration
  | Definition
  | Implementation
  | Highlight
  | References

(* The text of a hover, without the fences of its Markdown. *)
let hover_text hover =
  Get.member "contents" hover
  |> Get.member "value" |> Get.to_string |> String.split_on_char '\n'
  |> List.filter (fun line -> not (String.starts_with ~prefix:"```" line))
  |> String.concat "\n"

(* The files of a fixture of [Test_fixture] in a session, and what the client
   needs to ask about them. *)
type fixture_session = {
  directory : Path.t;
  text_of : Path.t -> string;
      (** the text of a file, from the directory of the fixture *)
  diagnostics : Test_fixture.Marks.diagnostic list;
      (** that the server publishes for the files that are open *)
  ask :
    string ->
    ?params:(string * Json.t) list ->
    Test_fixture.Marks.point ->
    (Json.t, Json.t) result;
      (** the answer to a request with its method at a point, and more params *)
  legend : Json.t;  (** what the numbers of a semantic token mean *)
}

(* Serve a client that has the files of the fixture [text] open, as it says,
   whose positions count characters as [encoding] says. The workspace has the
   [folders], or else the directory of the fixture, as in [session]. *)
let with_fixture ?(capabilities = []) ?folders ~encoding text f =
  let open Test_fixture in
  let fixture = Fixture.parse text in
  let capabilities =
    match capabilities_of encoding with
    | `Assoc general -> `Assoc (general @ capabilities)
  in
  session ~capabilities ?folders @@ fun session ->
  Fixture.write fixture session.directory;
  List.iter
    (fun ({ path; presence; text } : Fixture.file) ->
      if Fixture.is_open presence then
        open_file session (Path.to_string path, text))
    fixture.files;
  let text_of path =
    match
      List.find_opt
        (fun (file : Fixture.file) -> Path.equal file.path path)
        fixture.files
    with
    | Some { text; _ } -> text
    | None ->
        Format.kasprintf failwith "the fixture has no file at the path `%a`"
          Path.pp path
  in
  let diagnostics =
    published_diagnostics ~encoding session.directory text_of
      (session.received session.open_files)
  in
  let ask method_ ?(params = []) (point : Marks.point) =
    session.answer_of method_
      ([
         text_document session.directory (Path.to_string point.path);
         ( "position",
           protocol_position ~encoding (text_of point.path)
             (Source.Offset.to_int point.offset) );
       ]
      @ params)
  in
  let legend =
    Get.member "semanticTokensProvider" session.capabilities
    |> Get.member "legend"
  in
  f fixture { directory = session.directory; text_of; diagnostics; ask; legend }

(* Check what the server answers to [queries] at the questions of a fixture of
   [Test_fixture], against its labels ([Test_fixture.Name_checks]), and the
   diagnostics that it publishes for the files that are open. The client counts
   the characters of a position as [encoding] says. The workspace has the
   [folders], or else the directory of the fixture. *)
let check ?(encoding = Utf_16) ?folders queries text =
  let open Test_fixture in
  with_fixture ?folders ~encoding text
  @@ fun fixture { directory; text_of; diagnostics; ask; _ } ->
  let ask method_ ?params question =
    match ask method_ ?params question with
    | Ok result -> result
    | Error error -> failwith (Json.to_string error)
  in
  let span_in path json =
    span_of_range ~encoding (text_of path) (Get.member "range" json)
  in
  let locations method_ ?params question =
    ask method_ ?params question
    |> Get.to_list
    |> List.map (fun json : Name_checks.place ->
        let path = path_of_uri directory (Get.member "uri" json) in
        { path; span = span_in path json })
  in
  let references ~include_declaration =
    locations "textDocument/references"
      ~params:
        [
          ( "context",
            `Assoc [ ("includeDeclaration", `Bool include_declaration) ] );
        ]
  in
  let query : query -> Name_checks.query = function
    | Hover ->
        Summaries
          (fun question ->
            match ask "textDocument/hover" question with
            | `Null -> None
            | hover -> Some (hover_text hover))
    | Declaration -> Targets (Declaration, locations "textDocument/declaration")
    | Definition -> Targets (Definition, locations "textDocument/definition")
    | Implementation ->
        Targets (Definition, locations "textDocument/implementation")
    | Highlight ->
        Highlights
          (fun question ->
            ask "textDocument/documentHighlight" question
            |> Get.to_list
            |> List.map (fun json : Name_checks.place ->
                { path = question.path; span = span_in question.path json }))
    | References ->
        References
          {
            including_declarations = references ~include_declaration:true;
            excluding_declarations = references ~include_declaration:false;
          }
  in
  Name_checks.check fixture ~diagnostics (List.map query queries)

(* The message of an error, with the paths in it from [directory]. *)
let error_message directory error =
  Get.to_string (Get.member "message" error)
  |> String.replace_all ~sub:(Path.to_string directory ^ "/") ~by:""

let prepares_rename =
  ( "textDocument",
    `Assoc [ ("rename", `Assoc [ ("prepareSupport", `Bool true) ]) ] )

(* Check what the server answers to a rename to [new_name] at the questions of
   a fixture of [Test_fixture], against its labels
   ([Test_fixture.Rename_checks]). At each, the client asks
   [textDocument/prepareRename], whose range must be the name of the question,
   and then [textDocument/rename], unless the first is refused. The client
   counts the characters of a position as [encoding] says. The workspace has
   the [folders], or else the directory of the fixture. *)
let check_rename ?(encoding = Utf_16) ?folders ?(new_name = "renamed") text =
  let open Test_fixture in
  with_fixture ~capabilities:[ prepares_rename ] ?folders ~encoding text
  @@ fun fixture { directory; text_of; diagnostics; ask; _ } ->
  let span_in path range = span_of_range ~encoding (text_of path) range in
  let places_of_edit edit =
    Get.member "changes" edit |> Get.to_assoc
    |> List.concat_map (fun (uri, edits) ->
        let path = path_of_uri directory (`String uri) in
        Get.to_list edits
        |> List.map (fun edit : Marks.place ->
            if
              not
                (String.equal
                   (Get.to_string (Get.member "newText" edit))
                   new_name)
            then failwith (Json.to_string edit);
            { path; span = span_in path (Get.member "range" edit) }))
  in
  let rename (point : Marks.point) : Rename_checks.answer =
    match ask "textDocument/prepareRename" point with
    | Error error -> Refused (error_message directory error)
    | Ok range -> (
        let span = span_in point.path range in
        if not (Source.Offset.equal span.start point.offset) then
          Format.kasprintf failwith "prepareRename at %a gave %s" Path.pp
            point.path (Json.to_string range);
        match
          ask "textDocument/rename"
            ~params:[ ("newName", `String new_name) ]
            point
        with
        | Error error -> Refused (error_message directory error)
        | Ok edit -> Renamed (places_of_edit edit))
  in
  Rename_checks.check fixture ~diagnostics rename

(* The words of [Test_fixture.Completion_checks] for a kind of the protocol. *)
let word_of_completion_kind = function
  | 3 -> "function"
  | 5 -> "member"
  | 6 -> "variable"
  | 8 -> "module type"
  | 9 -> "module"
  | 21 -> "constant"
  | 22 -> "type"
  | kind -> Format.kasprintf failwith "an item of the kind %d" kind

(* Check what the server answers to [textDocument/completion] at the cursors of
   a fixture of [Test_fixture], against its labels
   ([Test_fixture.Completion_checks]). The answer must be complete, and its
   edits must all replace the same range. The client counts the characters of a
   position as [encoding] says. *)
let check_completion ?(encoding = Utf_16) text =
  let open Test_fixture in
  with_fixture ~encoding text @@ fun fixture { text_of; diagnostics; ask; _ } ->
  let complete (point : Marks.point) : Completion_checks.answer option =
    match ask "textDocument/completion" point with
    | Error error -> failwith (Json.to_string error)
    | Ok list -> (
        if Get.to_bool (Get.member "isIncomplete" list) then
          failwith "a list that is not complete";
        let edit item = Get.member "textEdit" item in
        let range item = Get.member "range" (edit item) in
        match Get.to_list (Get.member "items" list) with
        | [] -> None
        | first :: _ as items ->
            if
              not
                (List.for_all
                   (fun item -> Json.equal (range item) (range first))
                   items)
            then failwith "edits of several ranges";
            if Get.member "filterText" first <> `Null then
              failwith "the operator changes too: use [print_completed]";
            Some
              {
                replaces =
                  span_of_range ~encoding (text_of point.path) (range first);
                operator_edit = None;
                items =
                  List.map
                    (fun item : Completion_checks.item ->
                      {
                        inserted =
                          Get.to_string (Get.member "newText" (edit item));
                        kind =
                          word_of_completion_kind
                            (Get.to_int (Get.member "kind" item));
                      })
                    items;
              })
  in
  Completion_checks.check fixture ~diagnostics complete

(* The tokens of an answer to [textDocument/semanticTokens/full] about a file
   with the text [source], as their spans and the words of the [legend]. *)
let decode_tokens ~encoding ~legend source data =
  let words key =
    Get.member key legend |> Get.to_list |> List.map Get.to_string
  in
  let token_types = Iarray.of_list (words "tokenTypes") in
  let modifiers = words "tokenModifiers" in
  let position line character =
    offset_of_position ~encoding source
      (`Assoc [ ("line", `Int line); ("character", `Int character) ])
  in
  let rec decode line character = function
    | [] -> []
    | lines :: characters :: length :: token_type :: bits :: rest ->
        let character =
          if lines = 0 then character + characters else characters
        in
        let line = line + lines in
        let span =
          Source.Span.make (position line character)
            (position line (character + length))
        in
        let set =
          List.filteri (fun index _ -> bits land (1 lsl index) <> 0) modifiers
        in
        (span, String.concat " " (Iarray.get token_types token_type :: set))
        :: decode line character rest
    | _ -> failwith "a token that is not five numbers"
  in
  decode 0 0 data

(* Print the files of a fixture with each semantic token that the server gives
   for them, and each diagnostic, as a mark under it. The client counts the
   characters of a position as [encoding] says. *)
let print_semantic_tokens ?(encoding = Utf_16) text =
  let open Test_fixture in
  with_fixture ~encoding text @@ fun fixture { diagnostics; ask; legend; _ } ->
  let marks_of_tokens ({ path; text = source; _ } : Fixture.file) =
    match
      ask "textDocument/semanticTokens/full"
        { path; offset = Source.Offset.start_of_file }
    with
    | Error error -> failwith (Json.to_string error)
    | Ok answer ->
        Get.member "data" answer |> Get.to_list |> List.map Get.to_int
        |> decode_tokens ~encoding ~legend source
        |> List.map (fun (span, label) : Fixture.mark -> { path; span; label })
  in
  let mark_of_diagnostic ({ place; message; _ } : Marks.diagnostic) :
      Fixture.mark =
    { path = place.path; span = place.span; label = "diagnostic: " ^ message }
  in
  {
    fixture with
    marks =
      List.concat_map marks_of_tokens fixture.files
      @ List.map mark_of_diagnostic diagnostics;
  }
  |> Fixture.render |> print_string

(* Take the item that the label of each mark names, with the cursor at the mark,
   as an editor does: print the item, and the line with its edits. Each edit must
   be one that the protocol allows. *)
let print_completed ?(encoding = Utf_16) text =
  let open Test_fixture in
  with_fixture ~encoding text @@ fun fixture { text_of; ask; _ } ->
  let complete ({ path; span = { start = cursor; _ }; label } : Fixture.mark) =
    let text = text_of path in
    let edit json =
      ( span_of_range ~encoding text (Get.member "range" json),
        Get.to_string (Get.member "newText" json) )
    in
    let is_named item =
      String.equal (Get.to_string (Get.member "label" item)) (String.trim label)
    in
    match ask "textDocument/completion" { path; offset = cursor } with
    | Error error -> failwith (Json.to_string error)
    | Ok list ->
        let item =
          Get.to_list (Get.member "items" list) |> List.find is_named
        in
        let ((main, _) as main_edit) = edit (Get.member "textEdit" item) in
        let replaced = Source.Span.text text main in
        if
          String.contains replaced '\n'
          || not
               (Source.Offset.compare main.start cursor <= 0
               && Source.Offset.compare cursor main.stop <= 0)
        then failwith "an edit that is not around the cursor, on its line";
        let additional =
          match Get.member "additionalTextEdits" item with
          | `Null -> []
          | edits -> List.map edit (Get.to_list edits)
        in
        print_endline (Json.pretty_to_string item);
        Completion_checks.edited text (main_edit :: additional) |> print_string
  in
  List.iter complete fixture.marks
