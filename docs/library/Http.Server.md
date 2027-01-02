# Http.Server

Serve an HTTP/1.1 application under `midnite run`.

Write `import Http.Server as Server`. Call `Server.serve` inside the
action of a `Cli.program`. Grant exactly the endpoint the command asks
for, for example `--allow-listen=127.0.0.1:8080`. For tests, call the
application with an `Http.Request` instead.

The host handles one request per connection. Serve on loopback or
behind a trusted TLS front end configured to use HTTP/1.1.

**6 experimental** · Since 0.1.0

- `Error`: Why the server couldn't start, keep listening or shut down cleanly.
- `Listen`: The effect of asking the host to listen for HTTP requests.
- `Settings`: The address, port and limits for one HTTP listener.
- `describe`: Format a server error for display, for example in `Cli.Failure`.
- `local`: Default settings for a server on `127.0.0.1` at the given port.
- `serve`: Listen for complete requests and run `respond` under the caller's handlers.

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

Why the server couldn't start, keep listening or shut down cleanly.

`InvalidSettings` names the setting. `Denied` doesn't say whether
the address is available. `ListenerLimit` means the command already
has four listeners. `DrainTimedOut` means active requests outlasted
the shutdown deadline. Losing a client isn't a server error.

**Example**

```midnite
Http.Server.Denied("127.0.0.1:8080") /= Http.Server.AddressInUse("127.0.0.1:8080")
```

**Experimental** · Since 0.1.0

## `Listen`

```midnite
foreign effect Listen
```

The effect of asking the host to listen for HTTP requests.

`midnite run` supplies this effect but denies listening by default.
Pass `--allow-listen` for the exact address and port. There are no
operations to answer with `handle`, and `Task.simulate` doesn't start
a listener.

**Example**

```midnite
Http.Server.describe(Http.Server.Denied("127.0.0.1:8080")) ==
  "Listening denied. Run with --allow-listen=127.0.0.1:8080"
```

**Experimental** · Since 0.1.0

## `Settings`

```midnite
type Settings = Settings(address : String, port : Int, max_connections : Int, max_active : Int, max_request_bytes : Int, max_response_bytes : Int, head_ms : Int, body_ms : Int, application_ms : Int, write_ms : Int, drain_ms : Int)
# derives Eq
```

The address, port and limits for one HTTP listener.

Start with `Http.Server.local` and update the fields you need. Use a
numeric IPv4 address and a port from 1 to 65535. Only `127.0.0.1:0`
asks the OS for a free port. The host reports the bound address on
standard error.

Allow 1–128 connections, including incomplete reads, and 1–64 active
requests. Body limits count UTF-8 bytes, from 1 byte up to 256 KiB
per request and 4 MiB per response.

Timeouts range from 1 to 600,000 milliseconds. Each timer starts
when its stage begins. Progress doesn't restart it. Timeouts can't
interrupt a pure computation or cleanup.

**Example**

```midnite
Http.Server.Settings(..Http.Server.local(~port = 8080), max_active = 2).port == 8080
```

**Experimental** · Since 0.1.0

## `describe`

```midnite
fun describe(error : Error) : String
```

Format a server error for display, for example in `Cli.Failure`.

**Example**

```midnite
Http.Server.describe(Http.Server.AddressInUse("127.0.0.1:8080")) == "Address in use: 127.0.0.1:8080"
```

**Experimental** · Since 0.1.0

## `local`

```midnite
fun local(~port : Int) : Settings
```

Default settings for a server on `127.0.0.1` at the given port.

Allow 64 connections, 16 active requests, 64 KiB per request body and
256 KiB per response body. Wait up to 5 seconds for headers, 10 for
content, 5 for the application and 5 for the write. Allow 10 seconds
to finish active requests on termination.

**Example**

```midnite
Http.Server.local(~port = 8080).address == "127.0.0.1"
```

**Experimental** · Since 0.1.0

## `serve`

```midnite
fun serve(settings : Settings, respond : (Http.Request) uses e -> Http.Response) uses Listen, Task.Concurrent, e : Result<Unit, Error>
```

Listen for complete requests and run `respond` under the caller's handlers.

Install shared storage around this call, not inside `respond`. A busy
server can reject a request without running the application. A lost
client or expired deadline cancels the job but doesn't undo completed
operations.

A runtime failure such as division by zero in `respond`, its child jobs
or their cleanup stops only that request. The server cancels its other
jobs, waits for cleanup, reports the failure on standard error and sends
an empty 500 if it can still reply. This isn't an `Err` from `serve`
and doesn't undo completed changes. Return a response yourself for
expected errors. The host also reports invalid or oversized responses
and sends an empty 500.

On SIGTERM the server stops accepting requests and lets active ones
finish. A clean shutdown gives `Ok(Unit)`. If `drain_ms` expires,
the server cancels the remaining requests and returns
`Err(Http.Server.DrainTimedOut)` after cleanup.

Use `Task.race` to stop a background job when the server returns, or
vice versa. `Task.both` still waits for the other job.

With no listener to drain, SIGTERM cancels the command. Ctrl-C or loss
of the grant holder cancels without draining. Cancellation waits for
cleanup and releases the listener without returning to the caller.

**Example**

```midnite
(let
   fun answer(req : Http.Request) = if req.path == [] then Http.ok("hi") else Http.not_found()
   fun start() = Http.Server.serve(Http.Server.local(~port = 8080), answer)
 in
 answer(Http.request(~method = Http.Get, ~path = [])).body == "hi")
```

**Experimental** · Since 0.1.0
