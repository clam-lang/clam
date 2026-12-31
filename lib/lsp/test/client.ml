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

let replies directory messages =
  let input = Path.(directory / "input") in
  let output = Path.(directory / "output") in
  let initialize =
    request 0 "initialize"
      [
        ("capabilities", `Assoc []);
        ("rootUri", `String ("file://" ^ Path.to_string directory));
      ]
  in
  initialize :: messages |> List.map frame |> String.concat "" |> Fs.write input;
  In_channel.with_open_bin (Path.to_string input) (fun ic ->
      Out_channel.with_open_bin (Path.to_string output) (fun oc ->
          Clam_lsp.Server.run
            ~input:(Unix.descr_of_in_channel ic)
            ~output:(Unix.descr_of_out_channel oc)));
  In_channel.with_open_bin (Path.to_string output) frames

(* Where a client is, by the [n]th place a text is in a file. *)
type place = { file : string; text : string; nth : int }

let place ?(nth = 0) file text = { file; text; nth }

let offset_of source { text; nth; _ } =
  let rec find from left =
    let here = String.slice ~start:from ~stop:(from + String.length text) in
    match (String.equal (here source) text, left) with
    | true, 0 -> from
    | true, _ -> find (from + 1) (left - 1)
    | false, _ -> find (from + 1) left
  in
  find 0 nth

let path_in directory name = Path.join directory (Path.of_string name)

let uri directory name =
  `String ("file://" ^ Path.to_string (path_in directory name))

(* The UTF-16 code units in [text], as the protocol counts characters. *)
let utf_16_length text =
  let rec count from units =
    if from >= String.length text then units
    else
      let decoded = String.get_utf_8_uchar text from in
      count
        (from + Uchar.utf_decode_length decoded)
        (units + (Uchar.utf_16_byte_length (Uchar.utf_decode_uchar decoded) / 2))
  in
  count 0 0

let position directory files place =
  let _, source =
    List.find (fun (name, _) -> String.equal name place.file) files
  in
  let offset = offset_of source place in
  let { Source.Lines.line; column } =
    Source.Lines.position
      (Source.Lines.of_text source)
      (Source.Offset.of_int offset)
  in
  let line_start = offset - (column - 1) in
  let character =
    utf_16_length (String.sub source line_start (offset - line_start))
  in
  [
    ("textDocument", `Assoc [ ("uri", uri directory place.file) ]);
    ( "position",
      `Assoc [ ("line", `Int (line - 1)); ("character", `Int character) ] );
  ]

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

(* With the path that the URI has after the directory's. A highlight has no
   URI, as it is in the file of the request. *)
let show_location directory json =
  let start = Format.asprintf "file://%a/" Path.pp directory in
  match Get.member "uri" json with
  | `Null -> show_range (Get.member "range" json)
  | uri ->
      Format.asprintf "%s:%s"
        (Get.to_string uri |> String.replace_all ~sub:start ~by:"")
        (show_range (Get.member "range" json))

let show_result directory = function
  | `Null | `List [] -> "nothing"
  | `List locations ->
      String.concat ", " (List.map (show_location directory) locations)
  | hover ->
      Get.member "contents" hover
      |> Get.member "value" |> Get.to_string |> String.split_on_char '\n'
      |> List.filter (fun line -> not (String.starts_with ~prefix:"```" line))
      |> String.concat "\n"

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

let link directory (name, target) =
  Fs.symlink ~target:(Path.of_string target) (path_in directory name)

(* Open files and print the reply to a request at each place. Those that are
   [saved] are only on disk. [links] are symbolic links, with their targets.
   [params] are added to those of each request. *)
let ask ?(saved = []) ?(links = []) ?(params = []) method_ files places =
  in_directory @@ fun directory ->
  List.iter (save directory) saved;
  List.iter (link directory) links;
  let ask i place =
    request (i + 1) method_ (position directory files place @ params)
  in
  let replies =
    List.map (did_open directory) files @ List.mapi ask places
    |> replies directory
  in
  places
  |> List.iteri (fun i { text; _ } ->
      let is_reply reply = Get.member "id" reply = `Int (i + 1) in
      let reply = List.find is_reply replies in
      Format.printf "%s -> %s@." text
        (show_result directory (Get.member "result" reply)))

let hover files places = ask "textDocument/hover" files places

let definition ?saved files places =
  ask ?saved "textDocument/definition" files places

let declaration ?saved ?links files places =
  ask ?saved ?links "textDocument/declaration" files places

let implementation files places = ask "textDocument/implementation" files places
let highlight files places = ask "textDocument/documentHighlight" files places

let references ?saved ?(include_declaration = true) files places =
  ask ?saved
    ~params:
      [
        ("context", `Assoc [ ("includeDeclaration", `Bool include_declaration) ]);
      ]
    "textDocument/references" files places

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

(* Print what the server says it can do with [key], when it starts. *)
let capability key =
  in_directory @@ fun directory ->
  let reply =
    replies directory []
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
  send : Json.t -> unit;
  received : String.Set.t -> Json.t list;
      (** what the server has sent since the last time, once it has checked the
          files of the set *)
  mutable open_files : String.Set.t;
  mutable on_disk : disk_change String.Map.t;
      (** what happened to each file since the last [changed_on_disk] *)
}

module Ids = Set.Make (Int)

(* Serve a client that can wait for the server between two messages. *)
let session ?(capabilities = `Assoc []) f =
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
  let request_and_wait method_ params =
    until_replies (Ids.singleton (request method_ params))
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
  Fun.protect
    ~finally:(fun () ->
      Out_channel.close oc;
      Thread.join server;
      In_channel.close ic)
    (fun () ->
      ignore (request_and_wait "initialize" [ ("capabilities", capabilities) ]);
      send (notification "initialized" []);
      f
        {
          directory;
          send;
          received;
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
