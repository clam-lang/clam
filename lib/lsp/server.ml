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

(* The revision of the checks when the request that a fiber answers came. *)
let received_at : int Eio.Fiber.key = Eio.Fiber.create_key ()

class server ~sw ~background =
  object (self)
    inherit Rpc.server as super
    val checked : (Types.DocumentUri.t, Document.t) Hashtbl.t = Hashtbl.create 8

    val changed_at : (Types.DocumentUri.t, int) Hashtbl.t =
      (* the revision of the last change to each open file *)
      Hashtbl.create 8

    val header_cache = C_headers.Cache.create ()
    val mutable client_watches_files = false
    val mutable last_edited : Types.DocumentUri.t option = None

    (* [linol] calls the handlers of requests and of changes to documents
       through this. Each runs in a fiber of its own, and the next message is
       read while one waits. *)
    method spawn_query_handler f = Eio.Fiber.fork ~sw f

    (* Each request waits until the changes before it are checked, also one
       that [linol] answers itself, as about a file that is not open. So a
       reply comes after the diagnostics of the changes before it. *)
    method! on_request : type r.
        notify_back:_ ->
        server_request:_ ->
        id:Linol.Server.Req_id.t ->
        r Linol.Lsp.Client_request.t ->
        (r, Linol.Jsonrpc.Response.Error.t) result =
      fun ~notify_back ~server_request ~id request ->
        Eio.Fiber.with_binding received_at (Background.revision background)
        @@ fun () ->
        Background.await_settled background;
        super#on_request ~notify_back ~server_request ~id request

    (* What a change means for the checks is decided as the message is read:
       [linol] calls the handlers of changes in fibers, which can run after the
       next message. *)
    method! on_notification ~notify_back ~server_request notification =
      (match notification with
      | TextDocumentDidOpen { textDocument = { uri; _ } }
      | TextDocumentDidChange { textDocument = { uri; _ }; _ } ->
          self#edited uri
      | TextDocumentDidClose { textDocument = { uri } } ->
          Hashtbl.remove docs uri;
          Hashtbl.remove checked uri;
          Hashtbl.remove changed_at uri;
          Background.changed background
      | _ -> ());
      super#on_notification ~notify_back ~server_request notification

    method! on_req_initialize ~notify_back params =
      client_watches_files <- watches_files params;
      super#on_req_initialize ~notify_back params

    method! set_positionEncoding params =
      positionEncoding <- agreed_encoding params

    method! config_hover = Some (`Bool true)
    method! config_definition = Some (`Bool true)

    method! config_modify_capabilities capabilities =
      {
        capabilities with
        declarationProvider = Some (`Bool true);
        implementationProvider = Some (`Bool true);
      }

    method! on_req_hover ~notify_back:_ ~id:_ ~uri ~pos ~workDoneToken:_ _ =
      self#answer uri (fun document -> Hover.at document pos) |> Option.join

    method! on_req_definition ~notify_back:_ ~id:_ ~uri ~pos ~workDoneToken:_
        ~partialResultToken:_ _ =
      self#locations Definition.Definition uri pos

    method private locations goal uri position : Types.Locations.t option =
      self#answer uri (fun document ->
          `Location (Definition.at goal document position))

    (* Those that [linol] has no method for. *)
    method! on_request_unhandled : type r.
        notify_back:Rpc.notify_back ->
        id:Linol.Server.Req_id.t ->
        r Linol.Lsp.Client_request.t ->
        r =
      fun ~notify_back ~id request ->
        match request with
        | TextDocumentDeclaration { textDocument; position; _ } ->
            self#locations Definition.Declaration textDocument.uri position
        | TextDocumentImplementation { textDocument; position; _ } ->
            self#locations Definition.Definition textDocument.uri position
        | _ -> super#on_request_unhandled ~notify_back ~id request

    (* [answer uri f] is [f] of the analysis of [uri]. It is [None] for a
       file that is not open. The request has waited for the checks, so the
       analysis is of the text that it was about, unless that changed after it
       came. *)
    method private answer :
        'a. Types.DocumentUri.t -> (Document.t -> 'a) -> 'a option =
      fun uri f ->
        let received =
          match Eio.Fiber.get received_at with
          | Some revision -> revision
          | None -> failwith "a request is answered outside of [on_request]"
        in
        let changed_since_request =
          Hashtbl.find_opt changed_at uri
          |> Option.exists (fun changed -> changed > received)
        in
        match (Hashtbl.mem docs uri, Hashtbl.find_opt checked uri) with
        | false, _ -> None
        | true, _ when changed_since_request -> content_modified ()
        | true, Some document ->
            Some (Background.on_worker background (fun () -> f document))
        | true, None ->
            failwith "an open file has no analysis once the checks settle"

    (* Every open file is checked again, as any can include the one that
       changed. The one that was edited last comes first, as the user looks at
       it. The round stops when a newer change overtakes it. *)
    method check ~send ~revision =
      let edited_first (doc : Rpc.doc_state) =
        ( not (Option.equal Types.DocumentUri.equal last_edited (Some doc.uri)),
          doc.uri )
      in
      let open_docs =
        Hashtbl.to_seq_values docs |> List.of_seq
        |> List.sort (fun a b ->
            let edited_a, uri_a = edited_first a in
            let edited_b, uri_b = edited_first b in
            match Bool.compare edited_a edited_b with
            | 0 -> Types.DocumentUri.compare uri_a uri_b
            | order -> order)
      in
      let open_files =
        open_docs
        |> List.map (fun (doc : Rpc.doc_state) ->
            ({ uri = doc.uri; text = doc.content } : Document.open_file))
      in
      let encoding : Text_pos.encoding =
        match positionEncoding with `UTF8 -> Utf8 | `UTF16 -> Utf16
      in
      let analyse ({ uri; content; _ } : Rpc.doc_state) () =
        let document =
          Document.analyse encoding ~header_cache ~open_files
            { uri; text = content }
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
              Hashtbl.replace checked uri document;
              publish ~send ~version uri diagnostics;
              check_each rest
            end
      in
      check_each open_docs

    method private edited uri =
      last_edited <- Some uri;
      Background.changed background;
      Hashtbl.replace changed_at uri (Background.revision background)

    (* [on_notification] has done what these need. *)
    method on_notif_doc_did_open ~notify_back:_ _ ~content:_ = ()

    method on_notif_doc_did_change ~notify_back:_ _ _ ~old_content:_
        ~new_content:_ =
      ()

    method on_notif_doc_did_close ~notify_back { uri } =
      publish ~send:notify_back#send_notification uri []

    (* An open file is read from the client, so what is on disk for it does not
       matter. *)
    method private changed_on_disk changes =
      let is_open ({ uri; _ } : Types.FileEvent.t) = Hashtbl.mem docs uri in
      if not (List.for_all is_open changes) then Background.changed background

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
