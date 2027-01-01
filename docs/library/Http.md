# Http

Build and inspect HTTP requests and responses as values.

Write `import Http`. To test a route, pass a request to the same
function you give to `Http.Server.serve` and inspect the response.
Bodies are UTF-8 text. No value in this module owns a live connection.

**20 experimental** · Since 0.1.0

- `HeaderError`: Why a request or response header was rejected.
- `Headers`: Ordered header lines with lowercase names.
- `Method`: A case-sensitive HTTP request method.
- `Request`: A complete HTTP request with a decoded path and query.
- `Response`: An HTTP response with a status, headers and a UTF-8 body.
- `Status`: The final status of an HTTP response.
- `TargetError`: Why a request path or query couldn't be decoded.
- `code`: The three-digit status code.
- `fields`: All header lines in order, as pairs of lowercase names and original values.
- `headers`: Validate request headers and store their names in lowercase.
- `json`: A compact JSON response with the given status.
- `not_found`: A 404 response with an empty body.
- `ok`: A 200 response with a UTF-8 plain text body.
- `parse_method`: Match a method token exactly, returning `Other(token)` for unknown names.
- `parse_target`: Make a request from a path starting with `/` and an optional query.
- `request`: Make a test request from a method and decoded path segments.
- `response_headers`: Validate the headers an application can set on a response.
- `values`: All values for `name` in header order, ignoring ASCII case.
- `with_header`: Append a response header without overwriting earlier values.
- `with_json_body`: Set the request body to compact JSON and `Content-Type` to `application/json`.

## `HeaderError`

```midnite
type HeaderError =
  | InvalidName
  | InvalidValue
  | RepeatedHeader
  | ManagedHeader
# derives Eq
```

Why a request or response header was rejected.

`InvalidName` and `InvalidValue` identify the offending part of a line.
`RepeatedHeader` means a field that allows only one value appeared
twice. `ManagedHeader` means only the server can set that response field.

**Example**

```midnite
Http.headers([Pair("Bad Name", "x")]) == Err(Http.InvalidName)
```

**Experimental** · Since 0.1.0

## `Headers`

```midnite
type Headers
implement Eq for Headers
```

Ordered header lines with lowercase names.

Repeated lines stay separate. In particular, don't join `Set-Cookie`
values with commas. Equality compares the lines in order, with names
in lowercase.

**Example**

```midnite
Http.headers([]) == Ok(Http.request(~method = Http.Get, ~path = []).headers)
```

**Experimental** · Since 0.1.0

## `Method`

```midnite
type Method =
  | Get
  | Head
  | Post
  | Put
  | Patch
  | Delete
  | Options
  | Other(String)
# derives Eq
```

A case-sensitive HTTP request method.

`Other` keeps the spelling of an unrecognised method. A server may
reject methods it doesn't understand before calling the application.

**Example**

```midnite
Http.Get /= Http.Head
```

**Experimental** · Since 0.1.0

## `Request`

```midnite
type Request = Request(method : Method, path : List<String>, query : List<Pair<String, Option<String>>>, headers : Headers, body : String)
# derives Eq
```

A complete HTTP request with a decoded path and query.

Query pairs keep their order and distinguish a missing value from
an empty one. `?x&x=` gives `Pair("x", None)` followed by
`Pair("x", Some(""))`. A request without a body has `body = ""`.

**Example**

```midnite
Http.request(~method = Http.Get, ~path = ["items", "12"]).path == ["items", "12"]
```

**Experimental** · Since 0.1.0

## `Response`

```midnite
type Response = Response(status : Status, headers : Headers, body : String)
# derives Eq
```

An HTTP response with a status, headers and a UTF-8 body.

The server computes the length in bytes. It doesn't send a body
for `HEAD` requests or for statuses 204, 205 and 304.

**Example**

```midnite
Http.Response(..Http.ok(""), status = Http.NoContent).body == ""
```

**Experimental** · Since 0.1.0

## `Status`

```midnite
type Status =
  | Success
  | Created
  | Accepted
  | NoContent
  | ResetContent
  | MovedPermanently
  | Found
  | SeeOther
  | NotModified
  | TemporaryRedirect
  | PermanentRedirect
  | BadRequest
  | Unauthorized
  | Forbidden
  | NotFound
  | MethodNotAllowed
  | NotAcceptable
  | RequestTimeout
  | Conflict
  | Gone
  | ContentTooLarge
  | UnsupportedMediaType
  | UnprocessableContent
  | TooManyRequests
  | InternalServerError
  | NotImplemented
  | BadGateway
  | ServiceUnavailable
  | GatewayTimeout
# derives Eq
```

The final status of an HTTP response.

Use `Http.Success` for status 200. `Ok` is a `Result` constructor.

**Example**

```midnite
Http.ok("Hi").status == Http.Success
```

**Experimental** · Since 0.1.0

## `TargetError`

```midnite
type TargetError =
  | InvalidTarget
  | TargetTooLong
# derives Eq
```

Why a request path or query couldn't be decoded.

`InvalidTarget` means the target is malformed or unsafe. `TargetTooLong`
means it exceeds the length, segment or query pair limit.

**Example**

```midnite
Http.parse_target(~method = Http.Get, ~target = "/a%2fb") == Err(Http.InvalidTarget)
```

**Experimental** · Since 0.1.0

## `code`

```midnite
fun code(status : Status) : Int
```

The three-digit status code.

**Example**

```midnite
Http.code(Http.Created) == 201
```

**Experimental** · Since 0.1.0

## `fields`

```midnite
fun fields(collection : Headers) : List<Pair<String, String>>
```

All header lines in order, as pairs of lowercase names and original values.

**Example**

```midnite
Http.fields(Http.ok("Hi").headers) == [Pair("content-type", "text/plain; charset=utf-8")]
```

**Experimental** · Since 0.1.0

## `headers`

```midnite
fun headers(lines : List<Pair<String, String>>) : Result<Headers, HeaderError>
```

Validate request headers and store their names in lowercase.

Names must be HTTP tokens. Values may contain printable ASCII and
horizontal tabs. The HTTP/1.1 host preserves bytes from 128 through
255 as characters with the same numbers, not as UTF-8. Treat them
as opaque.

`Host`, `Content-Length`, `Content-Type`, `Authorization`, `Location`
and `Expect` must not repeat, even with different casing.

**Example**

```midnite
Http.headers([Pair("X-Note", "a\nb")]) == Err(Http.InvalidValue)
```

**Experimental** · Since 0.1.0

## `json`

```midnite
fun json(value : Json.Value, ~status : Status) : Response
```

A compact JSON response with the given status.

The body is `Json.to_string(value)` and the content type is `application/json`.

**Example**

```midnite
Http.json(Json.Boolean(True), ~status = Http.Created).body == "true"
```

**Experimental** · Since 0.1.0

## `not_found`

```midnite
fun not_found() : Response
```

A 404 response with an empty body.

**Example**

```midnite
Http.not_found().status == Http.NotFound
```

**Experimental** · Since 0.1.0

## `ok`

```midnite
fun ok(text : String) : Response
```

A 200 response with a UTF-8 plain text body.

**Example**

```midnite
Http.ok("Hello").body == "Hello"
```

**Experimental** · Since 0.1.0

## `parse_method`

```midnite
fun parse_method(token : String) : Method
```

Match a method token exactly, returning `Other(token)` for unknown names.

**Example**

```midnite
Http.parse_method("POST") == Http.Post
Http.parse_method("get") == Http.Other("get")
```

**Experimental** · Since 0.1.0

## `parse_target`

```midnite
fun parse_target(~method : Method, ~target : String) : Result<Request, TargetError>
```

Make a request from a path starting with `/` and an optional query.

The target is split before decoding percent escapes as UTF-8. `+`
stays `+`. Empty segments are kept except that `/` gives `[]`.
Don't decode the result again. The headers and body start empty.

Controls, fragments, dot segments and encoded path separators are
rejected. The limits are 8192 ASCII bytes, 128 path segments and
128 query pairs.

**Example**

```midnite
Http.parse_target(~method = Http.Get, ~target = "/a%20b/") ==
  Ok(Http.request(~method = Http.Get, ~path = ["a b", ""]))
Http.parse_target(~method = Http.Get, ~target = "/..") == Err(Http.InvalidTarget)
```

**Experimental** · Since 0.1.0

## `request`

```midnite
fun request(~method : Method, ~path : List<String>) : Request
```

Make a test request from a method and decoded path segments.

The query, headers and body start empty. Use `Http.parse_target`
instead to test the spelling of a path and query on the wire.

**Example**

```midnite
Http.request(~method = Http.Get, ~path = []).body == ""
```

**Experimental** · Since 0.1.0

## `response_headers`

```midnite
fun response_headers(lines : List<Pair<String, String>>) : Result<Headers, HeaderError>
```

Validate the headers an application can set on a response.

Names must be HTTP tokens. Values may contain only printable ASCII
and horizontal tabs. Leave framing, connection control, host and
content coding to the server. It checks the whole response before
writing it.

**Example**

```midnite
Http.response_headers([Pair("Content-Length", "1")]) == Err(Http.ManagedHeader)
```

**Experimental** · Since 0.1.0

## `values`

```midnite
fun values(collection : Headers, ~name : String) : List<String>
```

All values for `name` in header order, ignoring ASCII case.

An invalid or missing name gives `[]`. Match on `[value]` to require
exactly one occurrence.

**Example**

```midnite
Http.values(Http.ok("Hi").headers, ~name = "Content-Type") == ["text/plain; charset=utf-8"]
```

**Experimental** · Since 0.1.0

## `with_header`

```midnite
fun with_header(response : Response, ~name : String, ~value : String) : Result<Response, HeaderError>
```

Append a response header without overwriting earlier values.

`Http.response_headers` checks the complete set of lines. Repeating a
field such as `Content-Type` gives `Err(Http.RepeatedHeader)`.

**Example**

```midnite
Http.with_header(Http.ok(""), ~name = "Content-Type", ~value = "x") == Err(Http.RepeatedHeader)
```

**Experimental** · Since 0.1.0

## `with_json_body`

```midnite
fun with_json_body(req : Request, ~value : Json.Value) : Request
```

Set the request body to compact JSON and `Content-Type` to `application/json`.

This replaces any previous `Content-Type` and keeps the other headers.

**Example**

```midnite
(let
   req = Http.request(~method = Http.Post, ~path = [])
     |> Http.with_json_body(~value = Json.Null)
 in req.body) == "null"
```

**Experimental** · Since 0.1.0
