module Types = Linol.Lsp.Types
module Rpc = Linol.Jsonrpc2.Make (Eio_io)

(* UTF-8 when the client offers it, since spans count bytes. Every client has
   UTF-16. *)
let agreed_encoding (params : Types.InitializeParams.t) =
  match params.capabilities.general with
  | Some { positionEncodings = Some offered; _ }
    when List.exists
           (function Types.PositionEncodingKind.UTF8 -> true | _ -> false)
           offered ->
      `UTF8
  | Some _ | None -> `UTF16

let publish ~send ?version uri diagnostics =
  send
    (Linol.Lsp.Server_notification.PublishDiagnostics
       (Types.PublishDiagnosticsParams.create ~uri ?version ~diagnostics ()))

(* What a client is told when the file of its request changed while it waited.
   It asks again, about the new text. *)
let content_modified () =
  raise
    (Linol.Jsonrpc.Response.Error.E
       (Linol.Jsonrpc.Response.Error.make ~code:ContentModified
          ~message:"the file changed while the request waited" ()))

(* The folders of the workspace, where references are looked for. A client that
   gives no folders gives the root, or nothing. *)
let workspace_folders (params : Types.InitializeParams.t) =
  match (params.workspaceFolders, params.rootUri) with
  | Some (Some folders), _ ->
      List.map
        (fun ({ uri; _ } : Types.WorkspaceFolder.t) ->
          Client_files.path_of_uri uri)
        folders
  | (Some None | None), Some root -> [ Client_files.path_of_uri root ]
  | (Some None | None), None -> []

(* Whether the client can be asked to say when files change on disk. *)
let watches_files (params : Types.InitializeParams.t) =
  match params.capabilities.workspace with
  | Some
      { didChangeWatchedFiles = Some { dynamicRegistration = Some true; _ }; _ }
    ->
      true
  | Some _ | None -> false

(* Modules and C headers. A C header can have any other extension too, but to
   watch every file would check again whenever a build writes one. *)
let watch_files (notify_back : Rpc.notify_back) =
  let watcher =
    Types.FileSystemWatcher.create ~globPattern:(`Pattern "**/*.{clm,clmi,h}")
      ()
  in
  let options =
    Types.DidChangeWatchedFilesRegistrationOptions.create ~watchers:[ watcher ]
  in
  let registration =
    Types.Registration.create ~id:"watched-files"
      ~method_:"workspace/didChangeWatchedFiles"
      ~registerOptions:
        (Types.DidChangeWatchedFilesRegistrationOptions.yojson_of_t options)
      ()
  in
  let log_error = function
    | Ok () -> ()
    | Error (error : Linol.Jsonrpc.Response.Error.t) ->
        Logs.err (fun m -> m "the client watches no files: %s" error.message)
  in
  notify_back#send_request
    (ClientRegisterCapability
       (Types.RegistrationParams.create ~registrations:[ registration ]))
    log_error
  |> ignore

(* Whether the client asks whether a name can be renamed before it asks for
   the new name. The server may only say that it answers such a question to a
   client that says so. *)
let prepares_rename (params : Types.InitializeParams.t) =
  match params.capabilities.textDocument with
  | Some { rename = Some { prepareSupport = Some true; _ }; _ } -> true
  | Some _ | None -> false

(* The revision of the checks when the request that a fiber answers came. *)
let received_at : int Eio.Fiber.key = Eio.Fiber.create_key ()

let revision_of_request () =
  match Eio.Fiber.get received_at with
  | Some revision -> revision
  | None -> failwith "a request is answered outside of [on_request]"

let request_failed message =
  raise
    (Linol.Jsonrpc.Response.Error.E
       (Linol.Jsonrpc.Response.Error.make ~code:RequestFailed ~message ()))

let answer_or_fail = function
  | Ok answer -> answer
  | Error message -> request_failed message

(* What a request about a file can be answered from. *)
type answerable =
  | Not_open
  | Changed_since_request
  | Up_to_date of Document.t
  | Not_yet

class server ~sw ~background =
  object (self)
    inherit Rpc.server as super
    val checked : (Types.DocumentUri.t, Document.t) Hashtbl.t = Hashtbl.create 8

    val out_of_date : (Types.DocumentUri.t, unit) Hashtbl.t =
      (* the open files that read something that changed since their check *)
      Hashtbl.create 8

    val mutable dependencies = Dependencies.empty

    val waiting : (Types.DocumentUri.t, int) Hashtbl.t =
      (* how many requests wait for each file *)
      Hashtbl.create 8

    val changed_at : (Types.DocumentUri.t, int) Hashtbl.t =
      (* the revision of the last change to each open file *)
      Hashtbl.create 8

    val header_directories = C_compiler.(header_directories (of_environment ()))
    val header_cache = C_headers.Cache.create ()
    val interface_store = Interface_artifact.Store.create ()
    val mutable client_watches_files = false
    val mutable client_prepares_rename = false
    val mutable folders : Path.t list = []
    val mutable last_edited : Types.DocumentUri.t option = None

    (* [linol] calls the handlers of requests and of changes to documents
       through this. Each runs in a fiber of its own, and the next message is
       read while one waits. *)
    method spawn_query_handler f = Eio.Fiber.fork ~sw f

    (* Each request notes the revision that it came at, so that [answer] can
       see that its file changed after it came. *)
    method! on_request : type r.
        notify_back:_ ->
        server_request:_ ->
        id:Linol.Server.Req_id.t ->
        r Linol.Lsp.Client_request.t ->
        (r, Linol.Jsonrpc.Response.Error.t) result =
      fun ~notify_back ~server_request ~id request ->
        Eio.Fiber.with_binding received_at (Background.revision background)
        @@ fun () -> super#on_request ~notify_back ~server_request ~id request

    (* What a change means for the checks is decided as the message is read:
       [linol] calls the handlers of changes in fibers, which can run after the
       next message. *)
    method! on_notification ~notify_back ~server_request notification =
      (match notification with
      | TextDocumentDidOpen { textDocument = { uri; _ } } ->
          (* An include can find the open file where it found nothing, and no
             edge says so. Closing one is the same. *)
          self#edited uri ~affected:(uri :: self#open_uris)
      | TextDocumentDidChange { textDocument = { uri; _ }; _ } ->
          self#edited uri ~affected:(uri :: self#readers uri)
      | TextDocumentDidClose { textDocument = { uri } } ->
          Hashtbl.remove docs uri;
          Hashtbl.remove checked uri;
          Hashtbl.remove changed_at uri;
          Hashtbl.remove out_of_date uri;
          dependencies <- Dependencies.forget dependencies uri;
          self#mark_out_of_date self#open_uris;
          Background.changed background
      | _ -> ());
      super#on_notification ~notify_back ~server_request notification

    method! on_req_initialize ~notify_back params =
      client_watches_files <- watches_files params;
      client_prepares_rename <- prepares_rename params;
      folders <- workspace_folders params;
      super#on_req_initialize ~notify_back params

    method! set_positionEncoding params =
      positionEncoding <- agreed_encoding params

    method! config_hover = Some (`Bool true)
    method! config_definition = Some (`Bool true)

    (* These ask too, as the protocol has only single characters here. The
       answer is empty unless the cursor is after a `::`, a `.` or a `->`. *)
    method! config_completion =
      Some
        (Types.CompletionOptions.create ~triggerCharacters:[ ":"; "."; ">" ] ())

    method! config_modify_capabilities capabilities =
      {
        capabilities with
        declarationProvider = Some (`Bool true);
        implementationProvider = Some (`Bool true);
        documentHighlightProvider = Some (`Bool true);
        referencesProvider = Some (`Bool true);
        documentFormattingProvider = Some (`Bool true);
        semanticTokensProvider =
          Some
            (`SemanticTokensOptions
               (Types.SemanticTokensOptions.create ~full:(`Bool true)
                  ~legend:Semantic_tokens.legend ()));
        renameProvider =
          Some
            (if client_prepares_rename then
               `RenameOptions
                 (Types.RenameOptions.create ~prepareProvider:true ())
             else `Bool true);
      }

    method private encoding : Text_pos.encoding =
      match positionEncoding with `UTF8 -> Utf8 | `UTF16 -> Utf16

    method! on_req_hover ~notify_back:_ ~id:_ ~uri ~pos ~workDoneToken:_ _ =
      self#query uri (fun workspace document -> Hover.at workspace document pos)
      |> Option.join

    method! on_req_definition ~notify_back:_ ~id:_ ~uri ~pos ~workDoneToken:_
        ~partialResultToken:_ _ =
      self#locations Semantic.Definition.Definition uri pos

    method! on_req_completion ~notify_back:_ ~id:_ ~uri ~pos ~ctx:_
        ~workDoneToken:_ ~partialResultToken:_ _ =
      self#query uri (fun workspace document ->
          `CompletionList (Completion.at workspace document pos))

    method private locations goal uri position : Types.Locations.t option =
      self#query uri (fun workspace document ->
          `Location (Definition.at goal workspace document position))

    (* Those that [linol] has no method for. *)
    method! on_request_unhandled : type r.
        notify_back:Rpc.notify_back ->
        id:Linol.Server.Req_id.t ->
        r Linol.Lsp.Client_request.t ->
        r =
      fun ~notify_back ~id request ->
        match request with
        | TextDocumentDeclaration { textDocument; position; _ } ->
            self#locations Semantic.Definition.Declaration textDocument.uri
              position
        | TextDocumentImplementation { textDocument; position; _ } ->
            self#locations Semantic.Definition.Definition textDocument.uri
              position
        | TextDocumentReferences
            { textDocument; position; context = { includeDeclaration }; _ } ->
            self#query textDocument.uri (fun workspace document ->
                References.at ~include_declaration:includeDeclaration workspace
                  document position)
        | TextDocumentHighlight { textDocument; position; _ } ->
            self#query textDocument.uri (fun workspace document ->
                Highlight.at workspace document position)
        | SemanticTokensFull { textDocument; _ } ->
            self#query textDocument.uri Semantic_tokens.of_file
        | TextDocumentFormatting { textDocument; options; _ } ->
            self#format textDocument.uri options
        | TextDocumentPrepareRename { textDocument; position; _ } ->
            self#query textDocument.uri (fun workspace document ->
                Rename.prepare workspace document position)
            |> Option.map answer_or_fail
        | TextDocumentRename { textDocument; position; newName; _ } ->
            (* unlike the others, the type of this answer has no [None] *)
            self#query textDocument.uri (fun workspace document ->
                Rename.edit workspace document position ~new_name:newName)
            |> Option.value
                 ~default:(Error "cannot rename in a file that is not open")
            |> answer_or_fail
        | _ -> super#on_request_unhandled ~notify_back ~id request

    (* [format uri editor] formats the text of [uri] as the editor has it now,
       with what [Formatting] makes of the options [editor] of the request. It
       does not wait for a check. It is [None] for a file that is not open, and
       the error [ContentModified] when [uri] changed while it was formatted. *)
    method private format uri editor : Types.TextEdit.t list option =
      let received = revision_of_request () in
      let encoding = self#encoding in
      Option.map
        (fun ({ content; _ } : Rpc.doc_state) ->
          let edits =
            Background.on_worker background (fun () ->
                Formatting.edits encoding editor
                  (Client_files.path_of_uri uri)
                  content)
          in
          if self#changed_since uri ~received then content_modified ()
          else
            match edits with
            | Ok edits -> edits
            | Error message -> request_failed message)
        (self#find_doc uri)

    (* [query uri f] is [f] of what the queries of [Semantic] read for the
       request about [uri], and of its analysis, as for [answer]. *)
    method private query :
        'a.
        Types.DocumentUri.t ->
        (Semantic.Workspace.t -> Document.t -> 'a) ->
        'a option =
      fun uri f ->
        self#answer uri (fun document ->
            f (Document.workspace document) document)

    (* [answer uri f] is [f] of the analysis of [uri], once it is up to date
       with every change that [uri] depends on. Changes to other files do not
       hold it up. It is [None] for a file that is not open, and
       the error [ContentModified] when [uri] changed after the request came,
       as the text that it was about is gone. *)
    method private answer :
        'a. Types.DocumentUri.t -> (Document.t -> 'a) -> 'a option =
      fun uri f ->
        let received = revision_of_request () in
        let answerable () = self#answerable uri ~received in
        let ready () =
          match answerable () with
          | Not_open | Changed_since_request | Up_to_date _ -> true
          | Not_yet -> false
        in
        self#waiting_for uri (fun () -> Background.await background ready);
        match answerable () with
        | Not_open -> None
        | Changed_since_request -> content_modified ()
        | Up_to_date document ->
            let document = { document with client_files = self#client_files } in
            Some (Background.on_worker background (fun () -> f document))
        | Not_yet -> failwith "a request stopped waiting before its file was"

    method private changed_since uri ~received =
      Hashtbl.find_opt changed_at uri
      |> Option.exists (fun changed -> changed > received)

    method private answerable uri ~received =
      match (Hashtbl.mem docs uri, Hashtbl.find_opt checked uri) with
      | false, _ -> Not_open
      | true, _ when self#changed_since uri ~received -> Changed_since_request
      | true, Some document when not (Hashtbl.mem out_of_date uri) ->
          Up_to_date document
      | true, (Some _ | None) -> Not_yet

    (* [waiting_for uri wait] runs [wait], and the sweeps meanwhile check
       [uri] first. *)
    method private waiting_for uri wait =
      let count () = Hashtbl.find_opt waiting uri |> Option.value ~default:0 in
      Hashtbl.replace waiting uri (count () + 1);
      Fun.protect wait ~finally:(fun () ->
          match count () with
          | 1 -> Hashtbl.remove waiting uri
          | n -> Hashtbl.replace waiting uri (n - 1))

    (* The open files that are out of date are checked again, in the order of
       [Check_order]. The sweep stops when a newer change overtakes it. *)
    method check ~(send : Linol.Lsp.Server_notification.t -> unit) ~revision =
      let to_check =
        Hashtbl.to_seq_keys out_of_date
        |> Seq.filter (Hashtbl.mem docs)
        |> List.of_seq
        |> Check_order.sort ~waited_for:(Hashtbl.mem waiting) ~last_edited
        |> List.map (Hashtbl.find docs)
      in
      let client_files = self#client_files in
      let analyse ({ uri; content; _ } : Rpc.doc_state) () =
        let document =
          Document.analyse self#encoding ~header_directories ~header_cache
            ~interface_store ~client_files { uri; text = content }
        in
        (document, Diagnostics.of_document document)
      in
      let rec check_each = function
        | [] -> ()
        | ({ uri; version; _ } as doc : Rpc.doc_state) :: rest ->
            let document, diagnostics =
              Background.on_worker background (analyse doc)
            in
            if Background.revision background = revision then begin
              self#up_to_date uri document;
              publish ~send ~version uri diagnostics;
              Background.progressed background;
              check_each rest
            end
      in
      check_each to_check

    method private up_to_date uri (document : Document.t) =
      Hashtbl.replace checked uri document;
      Hashtbl.remove out_of_date uri;
      dependencies <- Dependencies.record dependencies uri document.files_read

    method private open_uris = Hashtbl.to_seq_keys docs |> List.of_seq

    method private client_files =
      Hashtbl.to_seq_values docs
      |> Seq.map (fun (doc : Rpc.doc_state) : Client_files.open_file ->
          { uri = doc.uri; text = doc.content })
      |> List.of_seq |> Client_files.make ~folders

    (* The open files whose last check read the file at [uri]. *)
    method private readers uri =
      Dependencies.readers dependencies (Client_files.canonical_path uri)

    method private mark_out_of_date uris =
      List.iter (fun uri -> Hashtbl.replace out_of_date uri ()) uris

    (* [edited uri ~affected] notes a change to the text of [uri] in the
       editor, which makes [affected] out of date. *)
    method private edited uri ~affected =
      last_edited <- Some uri;
      self#mark_out_of_date affected;
      Background.changed background;
      Hashtbl.replace changed_at uri (Background.revision background)

    (* [on_notification] has done what these need. *)
    method on_notif_doc_did_open ~notify_back:_ _ ~content:_ = ()

    method on_notif_doc_did_change ~notify_back:_ _ _ ~old_content:_
        ~new_content:_ =
      ()

    method on_notif_doc_did_close ~notify_back { uri } =
      publish ~send:notify_back#send_notification uri []

    (* A module that is open is read from the editor, so what is on disk for it
       does not matter, but a C header is always read from disk. A file that is
       new or gone can be one that an include looked
       for, which no edge says, so all open files are checked again. *)
    method private changed_on_disk changes =
      let affected ({ uri; type_ } : Types.FileEvent.t) =
        match type_ with
        | Changed -> self#readers uri
        | Created | Deleted -> self#open_uris
      in
      let read_from_editor ({ uri; _ } : Types.FileEvent.t) =
        Hashtbl.mem docs uri && Document.read_from_editor uri
      in
      match
        List.filter (fun change -> not (read_from_editor change)) changes
      with
      | [] -> ()
      | changes ->
          self#mark_out_of_date (List.concat_map affected changes);
          Background.changed background

    (* Those that [linol] has no method for. *)
    method! on_notification_unhandled ~notify_back notification =
      match notification with
      | Initialized -> if client_watches_files then watch_files notify_back
      | DidChangeWatchedFiles { changes } -> self#changed_on_disk changes
      | _ -> super#on_notification_unhandled ~notify_back notification
  end

(* When the input ends, the server still sends what the last changes give, as
   when a test writes all its messages at once. After `exit` it does not. *)
let run ~input ~output =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ic = Eio_io.input (Eio_unix.File.import_ro ~sw ~close_unix:false input) in
  let oc =
    Eio_io.output (Eio_unix.File.import_rw ~sw ~close_unix:false output)
  in
  let background = Background.create ~sw (Eio.Stdenv.domain_mgr env) in
  let server = new server ~sw ~background in
  let connection = Rpc.create ~ic ~oc (server :> Rpc.server) in
  let send = Rpc.send_server_notification connection in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Background.check_when_stale background (server#check ~send));
  Rpc.run ~shutdown:(fun () -> server#get_status = `ReceivedExit) connection;
  match server#get_status with
  | `ReceivedExit -> ()
  | `Running | `ReceivedShutdown -> Background.await_settled background
