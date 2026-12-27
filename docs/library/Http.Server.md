# Http.Server

Serve an application under `midnite run` (experimental).

Write `import Http.Server as Server`. Call `Server.serve` inside the
action of a `Cli.program`. Grant exactly the endpoint the command asks
for, for example `--allow-listen=127.0.0.1:8080`. For tests, call the
application with an `Http.Request` instead.

- `Error`: Why the server couldn't start or stopped. `InvalidSettings` names the setting. `Denied` doesn't say whether the address is available. There can be at most four simultaneous listeners in a command. Losing a client isn't a server error.
- `Listen`: Permission to ask the host to listen. `midnite run` supplies the host, not a grant. There are no operations to answer with `handle`, and `Task.simulate` doesn't start a listener.
- `Settings`: Per-listener limits. Start with `local` and update the fields you need. Use a numeric IPv4 address and a port from 1 to 65535. Only `127.0.0.1:0` asks the OS for a free port. The host reports the bound address on stderr.
- `describe`: A message suitable for `Cli.Failure`.
- `local`: Loopback only. Allow 64 connections, 16 active requests, 64 KiB in and 256 KiB out. Wait up to 5 seconds for headers, 10 for content, 5 for the answer and 5 for the write. Allow 10 seconds to drain on termination.
- `serve`: Run `respond` for complete requests using the caller's handlers. Install shared storage around this call, not inside `respond`. A busy server can reject a request without running the application. A lost client or expired deadline cancels the job but doesn't undo completed operations.

## `Error`

```midnite
type Error =
  | InvalidSettings(String)
  | Denied(String)
  | AddressInUse(String)
  | AddressUnavailable(String)
  | ListenerLimit
  | ListenFailed(String)
  | DrainTimedOut
# derives Eq
```

Why the server couldn't start or stopped. `InvalidSettings` names the
setting. `Denied` doesn't say whether the address is available. There
can be at most four simultaneous listeners in a command. Losing a client
isn't a server error.

```
Http.Server.Denied("127.0.0.1:8080") /= Http.Server.AddressInUse("127.0.0.1:8080")
```

## `Listen`

```midnite
foreign effect Listen
```

Permission to ask the host to listen. `midnite run` supplies the host,
not a grant. There are no operations to answer with `handle`, and
`Task.simulate` doesn't start a listener.

```
Http.Server.describe(Http.Server.Denied("127.0.0.1:8080")) ==
  "Listening denied. Run with --allow-listen=127.0.0.1:8080"
```

## `Settings`

```midnite
type Settings = Settings(address : String, port : Int, max_connections : Int, max_active : Int, max_request_bytes : Int, max_response_bytes : Int, head_ms : Int, body_ms : Int, application_ms : Int, write_ms : Int, drain_ms : Int)
# derives Eq
```

Per-listener limits. Start with `local` and update the fields you need.
Use a numeric IPv4 address and a port from 1 to 65535. Only `127.0.0.1:0`
asks the OS for a free port. The host reports the bound address on stderr.

Allow 1–128 connections, including incomplete reads, and 1–64 active
requests, at most one per connection in the HTTP/1.1 host. The body
limits count UTF-8 bytes, up to 256 KiB in and 4 MiB out. Timeouts are
1–600000 milliseconds each, measured from the start of the stage, not
reset on progress. They can't interrupt a pure computation or cleanup.

```
Http.Server.Settings(..Http.Server.local(~port = 8080), max_active = 2).port == 8080
```

## `describe`

```midnite
fun describe(error : Error) : String
```

A message suitable for `Cli.Failure`.

```
Http.Server.describe(Http.Server.AddressInUse("127.0.0.1:8080")) == "Address in use: 127.0.0.1:8080"
```

## `local`

```midnite
fun local(~port : Int) : Settings
```

Loopback only. Allow 64 connections, 16 active requests, 64 KiB in and
256 KiB out. Wait up to 5 seconds for headers, 10 for content, 5 for the
answer and 5 for the write. Allow 10 seconds to drain on termination.

```
Http.Server.local(~port = 8080).address == "127.0.0.1"
```

## `serve`

```midnite
fun serve(settings : Settings, respond : (Http.Request) uses e -> Http.Response) uses Listen, Task.Concurrent, e : Result<Unit, Error>
```

Run `respond` for complete requests using the caller's handlers. Install
shared storage around this call, not inside `respond`. A busy server
can reject a request without running the application. A lost client or
expired deadline cancels the job but doesn't undo completed operations.

An arithmetic failure such as division by zero in `respond`, its jobs
or their cleanup stops just that request. The server waits for cleanup,
reports the failure on standard error and sends an empty 500 if it can
still reply. An invalid or oversized response also gets an empty 500.
Completed changes aren't undone. For expected errors, return a response
yourself. A request failure isn't an `Err` from `serve`.

On SIGTERM, stop accepting and finish admitted requests. Return `Ok(Unit)`
after a clean shutdown or `Err(DrainTimedOut)` after cancelling survivors.
Use `Task.race` to stop a background job when the server returns, or
vice versa. `Task.both` still waits for the other job.

With no listener to drain, SIGTERM cancels the command. Ctrl-C or loss
of the grant holder cancels without draining. Cancellation waits for
cleanup and releases the listener without returning to the caller.

```
(let
   fun answer(req : Http.Request) = if req.path == [] then Http.ok("hi") else Http.not_found()
   fun start() = Http.Server.serve(Http.Server.local(~port = 8080), answer)
 in
 answer(Http.request(~method = Http.Get, ~path = [])).body == "hi")
```
