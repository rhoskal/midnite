open Lsp.Types

type termination = Normal | Exit_without_shutdown

type state =
  | Before_initialize
  | Initializing
  | Ready of Documents.t
  | Shut_down

let initialize =
  let sync =
    TextDocumentSyncOptions.create ~openClose:true ~change:Incremental
      ~save:(`SaveOptions (SaveOptions.create ~includeText:true ()))
      ()
  in
  let capabilities =
    ServerCapabilities.create ~positionEncoding:UTF16
      ~textDocumentSync:(`TextDocumentSyncOptions sync) ()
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

let request state (request : Jsonrpc.Request.t) =
  let open Jsonrpc.Response in
  let reject code message =
    (state, error request.id (Error.make ~code ~message ()))
  in
  let reply state method_ result =
    (state, ok request.id (Lsp.Client_request.yojson_of_result method_ result))
  in
  match state with
  | Before_initialize when request.method_ <> "initialize" ->
      reject ServerNotInitialized "The server has not been initialized"
  | Shut_down -> reject InvalidRequest "The server has shut down"
  | _ -> (
      match decode request with
      | Error _ ->
          reject InvalidParams ("Invalid parameters for " ^ request.method_)
      | Ok (E (Initialize _ as method_)) ->
          if state = Before_initialize then
            reply Initializing method_ initialize
          else reject InvalidRequest "The server is already initialized"
      | Ok (E Shutdown) -> reply Shut_down Shutdown ()
      | Ok _ -> reject MethodNotFound ("Unsupported method: " ^ request.method_)
      )

let run ~input ~output =
  let rec loop state =
    match Wire.read input with
    | None -> Ok Normal
    | Some (Request message) ->
        let state, response = request state message in
        Wire.write output (Response response);
        loop state
    | Some (Notification message) -> (
        match (state, message.method_) with
        | Shut_down, "exit" -> Ok Normal
        | _, "exit" -> Ok Exit_without_shutdown
        | Initializing, "initialized" -> loop (Ready Documents.empty)
        | Ready documents, _ ->
            loop (Ready (Documents.notify documents message))
        | _ -> loop state)
    | Some (Response _ | Batch_call _ | Batch_response _) -> loop state
  in
  try loop Before_initialize with
  | Lsp.Io.Error message | Sys_error message -> Error message
  | Yojson.Json_error _ | Jsonrpc.Json.Of_json _ ->
      Error "Invalid JSON-RPC message"
