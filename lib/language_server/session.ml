open Lsp.Types
open Editor

type termination = Normal | Exit_without_shutdown

type session = {
  client : ClientCapabilities.t;
  documents : Documents.t;
  worker : Worker.t;
}

type state =
  | Before_initialize
  | Initializing of
      ClientCapabilities.t * Analysis.library_sources option * string list
  | Ready of session
  | Shut_down

let initialize client =
  let codeActionProvider =
    if Refactoring.quick_fixes client then
      Some
        (`CodeActionOptions
           (CodeActionOptions.create ~codeActionKinds:[ QuickFix ] ()))
    else None
  in
  let renameProvider =
    if not (Refactoring.versioned client) then None
    else
      match client.textDocument with
      | Some { rename = Some { prepareSupport = Some true; _ }; _ } ->
          Some (`RenameOptions (RenameOptions.create ~prepareProvider:true ()))
      | _ -> Some (`Bool true)
  in
  let sync =
    TextDocumentSyncOptions.create ~openClose:true ~change:Incremental
      ~save:(`SaveOptions (SaveOptions.create ~includeText:true ()))
      ()
  in
  let capabilities =
    ServerCapabilities.create ~positionEncoding:UTF16 ?codeActionProvider
      ~referencesProvider:(`Bool true) ?renameProvider
      ~textDocumentSync:(`TextDocumentSyncOptions sync)
      ~documentFormattingProvider:(`Bool true) ~hoverProvider:(`Bool true)
      ~documentSymbolProvider:(`Bool true) ~definitionProvider:(`Bool true)
      ~completionProvider:
        (CompletionOptions.create ~triggerCharacters:[ "."; "~" ] ())
      ~signatureHelpProvider:
        (SignatureHelpOptions.create ~triggerCharacters:[ "("; "," ]
           ~retriggerCharacters:[ ")" ] ())
      ()
  in
  let serverInfo = ServerInfo.create ~name:"midnite" () in
  InitializeResult.create ~capabilities ~serverInfo ()

(* InitializeParams expects both nullable fields even for clients without a
   process ID or workspace root. *)
let decode (request : Jsonrpc.Request.t) =
  let nullable name fields =
    if List.mem_assoc name fields then fields else (name, `Null) :: fields
  in
  match (request.method_, request.params) with
  | "initialize", Some (`Assoc fields) ->
      let fields = fields |> nullable "processId" |> nullable "rootUri" in
      Lsp.Client_request.of_jsonrpc
        { request with params = Some (`Assoc fields) }
  | _ -> Lsp.Client_request.of_jsonrpc request

let workspaces (params : InitializeParams.t) =
  let roots =
    match params.workspaceFolders with
    | Some (Some (_ :: _ as folders)) ->
        List.map (fun (w : WorkspaceFolder.t) -> w.uri) folders
    | _ -> Option.to_list params.rootUri
  in
  let local uri =
    Option.map
      (fun root ->
        String.split_on_char '/' root
        |> List.fold_left
             (fun path -> function
               | "" | "." -> path | name -> Filename.concat path name)
             Filename.dir_sep)
      (Documents.local_path uri)
  in
  List.filter_map local roots

(* This is an explicit compiler-development option, not project discovery.
   A relative directory belongs to the client's workspace, never the server's
   working directory. Keep the client's spelling through symlinks. *)
let library_sources ~library ~files (params : InitializeParams.t) =
  let configured =
    match params.initializationOptions with
    | Some (`Assoc fields) -> List.assoc_opt "standardLibrarySources" fields
    | _ -> None
  in
  let invalid reason =
    Error ("initializationOptions.standardLibrarySources " ^ reason)
  in
  match configured with
  | None | Some `Null -> Ok None
  | Some (`String path) when path <> "" && not (String.contains path '\000')
    -> (
      let absolute =
        if not (Filename.is_relative path) then Some path
        else
          match (params.rootUri, params.workspaceFolders) with
          | Some uri, _ | None, Some (Some [ { uri; _ } ]) ->
              Option.map
                (fun root -> Filename.concat root path)
                (Documents.local_path uri)
          | _ -> None
      in
      let step dir = function
        | "" | "." -> dir
        | name -> Filename.concat dir name
      in
      match absolute with
      | None ->
          invalid
            "must be an absolute path when the client has no local workspace \
             root"
      | Some absolute ->
          let parts = String.split_on_char '/' absolute in
          if List.mem ".." parts then
            invalid "must not contain `..`; use an absolute path instead"
          else
            let directory = List.fold_left step Filename.dir_sep parts in
            Result.map Option.some
              (Analysis.library_sources ~library ~files ~directory))
  | _ -> invalid "must be a directory path"

(* The formatter verifies the whole result and owns whitespace, including
   significant spaces in strings. Never apply the client's generic trimming. *)
let format documents uri =
  let ( let* ) = Option.bind in
  let* document = Documents.find documents uri in
  let source = Lsp.Text_document.text document.contents in
  let filename = Option.value document.path ~default:document.uri in
  match Formatter.format ~filename source with
  | Error _ -> None
  | Ok text when text = source -> Some []
  | Ok newText ->
      let* range =
        Documents.range document { start = 0; stop = String.length source }
      in
      Some [ TextEdit.create ~range ~newText ]

let query ask { documents; worker; _ } id uri position ~cancel ~present send =
  let query =
    let ( let* ) = Option.bind in
    let* document = Documents.find documents uri in
    let* path = document.path in
    let* offset = Documents.offset document position in
    Some (path, offset, present document)
  in
  match query with
  | None -> send None
  | Some (path, offset, present) ->
      ask worker ~id ~path ~offset (function
        | `Cancelled -> cancel ()
        | `Resolved item -> send (Option.bind item present))

let request ~library ~files ~respond state (request : Jsonrpc.Request.t) =
  let open Jsonrpc.Response in
  let fail code message =
    respond (error request.id (Error.make ~code ~message ()))
  in
  let reject code message =
    fail code message;
    state
  in
  let reply ?(map = Fun.id) method_ result =
    let json = Lsp.Client_request.yojson_of_result method_ result in
    respond (ok request.id (map json))
  in
  match state with
  | Before_initialize when request.method_ <> "initialize" ->
      reject ServerNotInitialized "The server has not been initialized"
  | Shut_down -> reject InvalidRequest "The server has shut down"
  | _ -> (
      match (state, decode request) with
      | _, Error _ ->
          reject InvalidParams ("Invalid parameters for " ^ request.method_)
      | _, Ok (E (Initialize params as method_)) -> (
          if state <> Before_initialize then
            reject InvalidRequest "The server is already initialized"
          else
            match library_sources ~library ~files params with
            | Error message -> reject InvalidParams message
            | Ok sources ->
                reply method_ (initialize params.capabilities);
                Initializing (params.capabilities, sources, workspaces params))
      | _, Ok (E Shutdown) ->
          (match state with Ready s -> Worker.cancel s.worker | _ -> ());
          reply Shutdown ();
          Shut_down
      | Ready session, Ok (E method_) ->
          let cancel () = fail RequestCancelled "Request cancelled" in
          let documents = session.documents in
          let assist = Worker.assist ~documents in
          let spelling value =
            match Documents.find documents (Lsp.Uri.of_string value) with
            | Some document -> document.uri
            | None -> value
          in
          let map = Documents.restore_uris ~spelling in
          let refactor run uri position send =
            let ask worker ~id ~path ~offset =
              Worker.refactor worker ~documents ~id ~path ~offset
                ~run:(run ~offset)
            in
            query ask session request.id uri position ~cancel
              ~present:(fun _ -> Option.some)
              send
          in
          (match method_ with
          | TextDocumentReferences params ->
              refactor
                (Refactoring.references
                   ~include_declaration:params.context.includeDeclaration)
                params.textDocument.uri params.position (reply ~map method_)
          | TextDocumentPrepareRename params ->
              if Refactoring.versioned session.client then
                refactor Refactoring.prepare params.textDocument.uri
                  params.position (reply method_)
              else reply method_ None
          | TextDocumentRename params ->
              if not (Refactoring.versioned session.client) then
                reply method_ None
              else
                refactor (Refactoring.rename ~documents ~name:params.newName)
                  params.textDocument.uri params.position (function
                  | Some (Error message) -> fail RequestFailed message
                  | Some (Ok edit) -> reply ~map method_ (Some edit)
                  | None -> reply method_ None)
          | CodeAction params -> (
              let uri = params.textDocument.uri in
              let selection =
                let ( let* ) = Option.bind in
                let* document = Documents.find documents uri in
                let* path = document.path in
                let* start = Documents.offset document params.range.start in
                let* stop = Documents.offset document params.range.end_ in
                if start <= stop then
                  Some (path, Common.Location.{ start; stop })
                else None
              in
              let quick =
                match params.context.only with
                | None -> true
                | Some kinds ->
                    List.exists
                      (function
                        | CodeActionKind.QuickFix | Empty -> true | _ -> false)
                      kinds
              in
              match selection with
              | Some (path, selection)
                when quick && Refactoring.quick_fixes session.client ->
                  Worker.refactor ~warning:params.range session.worker
                    ~documents ~id:request.id ~path ~offset:selection.start
                    ~run:(Refactoring.actions ~documents ~selection) (function
                    | `Cancelled -> cancel ()
                    | `Resolved items -> reply ~map method_ items)
              | _ -> reply method_ None)
          | TextDocumentCompletion params ->
              query assist session request.id params.textDocument.uri
                params.position ~cancel
                ~present:(Presentation.completion ~client:session.client)
                (reply method_)
          | SignatureHelp params ->
              query assist session request.id params.textDocument.uri
                params.position ~cancel
                ~present:(Presentation.signature ~client:session.client)
                (reply method_)
          | TextDocumentHover params ->
              query Worker.query session request.id params.textDocument.uri
                params.position ~cancel
                ~present:(Presentation.hover ~client:session.client)
                (reply method_)
          | TextDocumentDefinition params ->
              let present _ (item : Checks.resolution) =
                Option.map (fun loc -> `SingleLocation loc) item.target
              in
              query Worker.query session request.id params.textDocument.uri
                params.position ~cancel ~present (reply ~map method_)
          | DocumentSymbol params -> (
              match
                Documents.find session.documents params.textDocument.uri
              with
              | None -> reply method_ None
              | Some document ->
                  let symbols =
                    Presentation.symbols ~client:session.client document
                  in
                  let map =
                    match symbols with
                    | Some (`SymbolInformation _) ->
                        Documents.restore_uris ~spelling:(fun _ -> document.uri)
                    | _ -> Fun.id
                  in
                  reply ~map method_ symbols)
          | TextDocumentFormatting params ->
              reply method_ (format session.documents params.textDocument.uri)
          | _ -> fail MethodNotFound ("Unsupported method: " ^ request.method_));
          state
      | _, Ok _ -> reject ServerNotInitialized "The server is not ready")

let watch ~sources (client : ClientCapabilities.t) =
  match client.workspace with
  | Some
      { didChangeWatchedFiles = Some { dynamicRegistration = Some true; _ }; _ }
    ->
      let watcher pattern =
        FileSystemWatcher.create ~globPattern:(`Pattern pattern) ()
      in
      let pattern = "**/*" ^ Frontend.Loader.extension in
      let watchers =
        [ watcher pattern; watcher ("**/" ^ Frontend.Workspace.manifest) ]
        @
        match sources with
        | None -> []
        | Some _ -> [ watcher (Frontend.Library_source.table pattern) ]
      in
      let registerOptions =
        DidChangeWatchedFilesRegistrationOptions.yojson_of_t { watchers }
      in
      let id = "midnite.files" in
      let registration =
        Registration.create ~id ~method_:"workspace/didChangeWatchedFiles"
          ~registerOptions ()
      in
      Some
        (Lsp.Server_request.to_jsonrpc_request
           (ClientRegisterCapability { registrations = [ registration ] })
           ~id:(`String id))
  | _ -> None

let synchronize ({ worker; documents; _ } as session)
    (message : Jsonrpc.Notification.t) =
  match message.method_ with
  | "workspace/didChangeWatchedFiles" | "$/cancelRequest" ->
      (match Lsp.Client_notification.of_jsonrpc message with
      | Ok (CancelRequest id) -> Worker.cancel_query worker id
      | Ok (DidChangeWatchedFiles { changes }) ->
          Worker.watched worker ~documents changes
      | _ -> ());
      session
  | _ ->
      let documents, event = Documents.notify documents message in
      Option.iter (Worker.document worker ~documents) event;
      { session with documents }

let run ~library ~files ~project ~on_worker_error ~input ~output =
  let writer = Mutex.create () in
  let send packet = Mutex.protect writer (fun () -> Wire.write output packet) in
  let publish message = send (Notification message) in
  let respond message = send (Response message) in
  let rec loop state =
    match Wire.read input with
    | None -> Ok Normal
    | Some (Request message) ->
        loop (request ~library ~files ~respond state message)
    | Some (Notification message) -> (
        match (state, message.method_) with
        | Shut_down, "exit" -> Ok Normal
        | _, "exit" -> Ok Exit_without_shutdown
        | Initializing (client, sources, roots), "initialized" ->
            Option.iter (fun r -> send (Request r)) (watch ~sources client);
            let project root =
              if
                root <> Filename.dir_sep && List.mem root roots
                && not (List.mem ".." (String.split_on_char '/' root))
              then project root
              else
                Error
                  (Printf.sprintf "Open `%s` as a project to check all callers."
                     root)
            in
            Worker.with_worker ?sources ~library ~files ~project ~client
              ~publish ~on_failure:on_worker_error (fun worker ->
                loop (Ready { client; documents = Documents.empty; worker }))
        | Ready session, _ -> loop (Ready (synchronize session message))
        | _ -> loop state)
    | Some (Response _ | Batch_call _ | Batch_response _) -> loop state
  in
  try loop Before_initialize with
  | Lsp.Io.Error message | Sys_error message -> Error message
  | Yojson.Json_error _ | Jsonrpc.Json.Of_json _ ->
      Error "Invalid JSON-RPC message"
