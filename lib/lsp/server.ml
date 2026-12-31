module Types = Linol.Lsp.Types

(* [linol] can work with several libraries for concurrency, and is given one as
   a module. This one has none: messages are handled one at a time, so a value
   that is still to come is just the value. *)
module Blocking = struct
  type 'a t = 'a

  let return x = x
  let failwith = failwith
  let ( let+ ) x f = f x
  let ( let* ) x f = f x
  let ( and+ ) a b = (a, b)

  type env = unit
  type nonrec in_channel = in_channel
  type nonrec out_channel = out_channel

  let stdin () = stdin
  let stdout () = stdout
  let read = really_input
  let read_line = input_line

  let write channel bytes start length =
    output channel bytes start length;
    flush channel

  let write_string channel text =
    output_string channel text;
    flush channel

  let fail exn backtrace = Printexc.raise_with_backtrace exn backtrace

  let catch f handler =
    try f () with exn -> handler exn (Printexc.get_raw_backtrace ())
end

module Rpc = Linol.Jsonrpc2.Make (Blocking)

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

let publish ~(notify_back : Rpc.notify_back) ?version uri diagnostics =
  Types.PublishDiagnosticsParams.create ~uri ?version ~diagnostics ()
  |> fun params ->
  notify_back#send_notification
    (Linol.Lsp.Server_notification.PublishDiagnostics params)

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

class server =
  object (self)
    inherit Rpc.server as super
    val checked : (Types.DocumentUri.t, Document.t) Hashtbl.t = Hashtbl.create 8
    val header_cache = C_headers.Cache.create ()
    val mutable client_watches_files = false
    method spawn_query_handler f = f ()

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
      Hashtbl.find_opt checked uri
      |> Option.and_then (fun doc -> Hover.at doc pos)

    method! on_req_definition ~notify_back:_ ~id:_ ~uri ~pos ~workDoneToken:_
        ~partialResultToken:_ _ =
      self#locations Definition.Definition uri pos

    method private locations goal uri position : Types.Locations.t option =
      Hashtbl.find_opt checked uri
      |> Option.map (fun doc -> `Location (Definition.at goal doc position))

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

    (* Every open file is checked again, as any can include the one that
       changed. *)
    method private recheck ~notify_back =
      let open_docs =
        Hashtbl.to_seq_values docs |> List.of_seq
        |> List.sort (fun (a : Rpc.doc_state) (b : Rpc.doc_state) ->
            Types.DocumentUri.compare a.uri b.uri)
      in
      let open_files =
        open_docs
        |> List.map (fun (doc : Rpc.doc_state) ->
            ({ uri = doc.uri; text = doc.content } : Document.open_file))
      in
      let encoding : Text_pos.encoding =
        match positionEncoding with `UTF8 -> Utf8 | `UTF16 -> Utf16
      in
      open_docs
      |> List.iter (fun ({ uri; content; version; _ } : Rpc.doc_state) ->
          let doc =
            Document.analyse encoding ~header_cache ~open_files
              { uri; text = content }
          in
          Hashtbl.replace checked uri doc;
          publish ~notify_back ~version uri (Diagnostics.of_document doc))

    method on_notif_doc_did_open ~notify_back _ ~content:_ =
      self#recheck ~notify_back

    method on_notif_doc_did_change ~notify_back _ _ ~old_content:_
        ~new_content:_ =
      self#recheck ~notify_back

    method on_notif_doc_did_close ~notify_back { uri } =
      Hashtbl.remove docs uri;
      Hashtbl.remove checked uri;
      publish ~notify_back uri [];
      self#recheck ~notify_back

    (* An open file is read from the client, so what is on disk for it does not
       matter. *)
    method private changed_on_disk ~notify_back changes =
      let is_open ({ uri; _ } : Types.FileEvent.t) = Hashtbl.mem docs uri in
      if not (List.for_all is_open changes) then self#recheck ~notify_back

    (* Those that [linol] has no method for. *)
    method! on_notification_unhandled ~notify_back notification =
      match notification with
      | Initialized -> if client_watches_files then watch_files notify_back
      | DidChangeWatchedFiles { changes } ->
          self#changed_on_disk ~notify_back changes
      | _ -> super#on_notification_unhandled ~notify_back notification
  end

let run ic oc =
  let server = new server in
  let connection = Rpc.create ~ic ~oc (server :> Rpc.server) in
  Rpc.run ~shutdown:(fun () -> server#get_status = `ReceivedExit) connection
