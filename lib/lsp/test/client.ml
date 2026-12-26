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

let rec frames channel =
  match In_channel.input_line channel with
  | None -> []
  | Some header ->
      let length = Scanf.sscanf header "Content-Length: %d" Fun.id in
      ignore (In_channel.input_line channel);
      let body = really_input_string channel length in
      Json.from_string body :: frames channel

let in_directory f =
  let directory = Unix.realpath (Filename.temp_dir "clam-lsp" "") in
  let rec remove path =
    if (Unix.lstat path).st_kind = S_DIR then (
      Sys.readdir path
      |> Array.iter (fun name -> remove (Filename.concat path name));
      Sys.rmdir path)
    else Sys.remove path
  in
  Fun.protect ~finally:(fun () -> remove directory) @@ fun () -> f directory

let replies directory messages =
  let input = Filename.concat directory "input" in
  let output = Filename.concat directory "output" in
  let initialize = request 0 "initialize" [ ("capabilities", `Assoc []) ] in
  Out_channel.with_open_bin input (fun channel ->
      initialize :: messages
      |> List.iter (fun m -> output_string channel (frame m)));
  In_channel.with_open_bin input (fun ic ->
      Out_channel.with_open_bin output (fun oc -> Clam_lsp.Server.run ic oc));
  In_channel.with_open_bin output frames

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

let uri directory name = `String ("file://" ^ Filename.concat directory name)

let position directory files place =
  let _, source =
    List.find (fun (name, _) -> String.equal name place.file) files
  in
  let { Source.Lines.line; column } =
    Source.Lines.position (Source.Lines.of_text source) (offset_of source place)
  in
  [
    ("textDocument", `Assoc [ ("uri", uri directory place.file) ]);
    ( "position",
      `Assoc [ ("line", `Int (line - 1)); ("character", `Int (column - 1)) ] );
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

let base json = Filename.basename (Get.to_string json)

let show_range json =
  let point name =
    let point = Get.member name json in
    Format.asprintf "%d:%d"
      (Get.to_int (Get.member "line" point) + 1)
      (Get.to_int (Get.member "character" point) + 1)
  in
  point "start" ^ "-" ^ point "end"

let show_diagnostic json =
  Format.printf "  %s %s@."
    (show_range (Get.member "range" json))
    (Get.to_string (Get.member "message" json)
    |> String.split_on_char '\n' |> String.concat " | ")

let show_published reply =
  match Get.member "method" reply with
  | `String "textDocument/publishDiagnostics" ->
      let params = Get.member "params" reply in
      Format.printf "%s:@." (base (Get.member "uri" params));
      List.iter show_diagnostic (Get.to_list (Get.member "diagnostics" params))
  | _ -> ()

(* With the path that the URI has after the directory's. *)
let show_location directory json =
  let start = Format.asprintf "file://%s/" directory in
  Format.asprintf "%s:%s"
    (Get.to_string (Get.member "uri" json)
    |> String.replace_all ~sub:start ~by:"")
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
  |> replies directory |> List.iter show_published

let save directory (name, text) =
  let path = Filename.concat directory name in
  let parent = Filename.dirname path in
  if not (Sys.file_exists parent) then Sys.mkdir parent 0o777;
  Out_channel.with_open_bin path (fun channel -> output_string channel text)

let link directory (name, target) =
  Unix.symlink target (Filename.concat directory name)

(* Open files and print the reply to a request at each place. Those that are
   [saved] are only on disk. [links] are symbolic links, with their targets. *)
let ask ?(saved = []) ?(links = []) method_ files places =
  in_directory @@ fun directory ->
  List.iter (save directory) saved;
  List.iter (link directory) links;
  let ask i place = request (i + 1) method_ (position directory files place) in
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

let implementation ?saved files places =
  ask ?saved "textDocument/implementation" files places
