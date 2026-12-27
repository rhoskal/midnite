# Http

Requests and responses as values (experimental).

Write `import Http`. Pass a request to the same function you give to
`Http.Server.serve`. Inspect the answer without opening a connection.
Bodies are UTF-8 text. No value in this module owns a live connection.

- `HeaderError`: An invalid field name or value, a repeated singleton, or a field that the application may not set in a response.
- `Headers`: Ordered header lines. Names are stored in lowercase. Repeated lines stay separate: in particular don't join `Set-Cookie` values with commas. Equality compares the lines in order, with names in lowercase.
- `Method`: A request method. Names are case-sensitive. A particular server may reject methods it doesn't understand before calling the application.
- `Request`: A complete request. Path segments and query pairs are already decoded. `?x&x=` gives `Pair("x", None)` followed by `Pair("x", Some(""))`. No body is `""`.
- `Response`: A complete answer. The server computes the length in bytes. It doesn't send a body for HEAD or for statuses 204, 205 and 304.
- `Status`: Final response statuses. Use `Success` for 200; `Ok` is a result.
- `TargetError`: An unsafe or malformed target, or one beyond the decoding limits.
- `code`: The three-digit status code.
- `fields`: All the lines, in order.
- `headers`: Check request header lines. Use token names. Values may contain printable ASCII and horizontal tabs. The HTTP/1.1 host preserves other bytes from 128 to 255 as characters with the same numbers, not as UTF-8. Treat them as opaque. `Host`, `Content-Length`, `Content-Type`, `Authorization`, `Location` and `Expect` must not repeat, even with different casing.
- `json`: A compact JSON response with the given status.
- `not_found`: A 404 response with an empty body.
- `ok`: A 200 response with a UTF-8 plain text body.
- `parse_method`: Recognize a method token, keeping the spelling of an unknown method.
- `parse_target`: Read an origin-form target (a path starting with `/` and an optional query). Split before decoding percent escapes as UTF-8. `+` stays `+`. Reject controls, fragments, dot segments and encoded path separators. Keep empty segments except that `/` gives `[]`. Don't decode again. At most 8192 ASCII bytes, 128 segments and 128 query pairs.
- `request`: Make a request for a test from a method and decoded path segments. Use `parse_target` instead when testing the spelling on the wire.
- `response_headers`: Check response fields. Values must be printable ASCII or horizontal tabs. Leave framing, connection control, host and content coding to the server. It checks the whole answer before writing.
- `values`: All the values with this name, ignoring ASCII case. Match on `[value]` to require exactly one.
- `with_header`: Append one response header. Doesn't overwrite an earlier value.
- `with_json_body`: Replace the request body and any Content-Type with compact JSON and `application/json`.

## `HeaderError`

```midnite
type HeaderError =
  | InvalidName
  | InvalidValue
  | RepeatedHeader
  | ManagedHeader
# derives Eq
```

An invalid field name or value, a repeated singleton, or a field that
the application may not set in a response.

```
Http.headers([Pair("Bad Name", "x")]) == Err(Http.InvalidName)
```

## `Headers`

```midnite
type Headers
implement Eq for Headers
```

Ordered header lines. Names are stored in lowercase. Repeated lines
stay separate: in particular don't join `Set-Cookie` values with commas.
Equality compares the lines in order, with names in lowercase.

```
Http.headers([]) == Ok(Http.request(~method = Http.Get, ~path = []).headers)
```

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

A request method. Names are case-sensitive. A particular server may
reject methods it doesn't understand before calling the application.

```
Http.Get /= Http.Head
```

## `Request`

```midnite
type Request = Request(method : Method, path : List<String>, query : List<Pair<String, Option<String>>>, headers : Headers, body : String)
# derives Eq
```

A complete request. Path segments and query pairs are already decoded.
`?x&x=` gives `Pair("x", None)` followed by `Pair("x", Some(""))`.
No body is `""`.

```
Http.request(~method = Http.Get, ~path = ["items", "12"]).path == ["items", "12"]
```

## `Response`

```midnite
type Response = Response(status : Status, headers : Headers, body : String)
# derives Eq
```

A complete answer. The server computes the length in bytes. It doesn't
send a body for HEAD or for statuses 204, 205 and 304.

```
Http.Response(..Http.ok(""), status = Http.NoContent).body == ""
```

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

Final response statuses. Use `Success` for 200; `Ok` is a result.

```
Http.ok("Hi").status == Http.Success
```

## `TargetError`

```midnite
type TargetError =
  | InvalidTarget
  | TargetTooLong
# derives Eq
```

An unsafe or malformed target, or one beyond the decoding limits.

```
Http.parse_target(~method = Http.Get, ~target = "/a%2fb") == Err(Http.InvalidTarget)
```

## `code`

```midnite
fun code(status : Status) : Int
```

The three-digit status code.

```
Http.code(Http.Created) == 201
```

## `fields`

```midnite
fun fields(collection : Headers) : List<Pair<String, String>>
```

All the lines, in order.

```
Http.fields(Http.ok("Hi").headers) == [Pair("content-type", "text/plain; charset=utf-8")]
```

## `headers`

```midnite
fun headers(lines : List<Pair<String, String>>) : Result<Headers, HeaderError>
```

Check request header lines. Use token names. Values may contain printable
ASCII and horizontal tabs. The HTTP/1.1 host preserves other bytes from
128 to 255 as characters with the same numbers, not as UTF-8. Treat them
as opaque. `Host`, `Content-Length`, `Content-Type`, `Authorization`,
`Location` and `Expect` must not repeat, even with different casing.

```
Http.headers([Pair("X-Note", "a\nb")]) == Err(Http.InvalidValue)
```

## `json`

```midnite
fun json(value : Json.Value, ~status : Status) : Response
```

A compact JSON response with the given status.

```
Http.json(Json.Boolean(True), ~status = Http.Created).body == "true"
```

## `not_found`

```midnite
fun not_found() : Response
```

A 404 response with an empty body.

```
Http.not_found().status == Http.NotFound
```

## `ok`

```midnite
fun ok(text : String) : Response
```

A 200 response with a UTF-8 plain text body.

```
Http.ok("Hello").body == "Hello"
```

## `parse_method`

```midnite
fun parse_method(token : String) : Method
```

Recognize a method token, keeping the spelling of an unknown method.

```
Http.parse_method("POST") == Http.Post
Http.parse_method("get") == Http.Other("get")
```

## `parse_target`

```midnite
fun parse_target(~method : Method, ~target : String) : Result<Request, TargetError>
```

Read an origin-form target (a path starting with `/` and an optional
query). Split before decoding percent escapes as UTF-8. `+` stays `+`.
Reject controls, fragments, dot segments and encoded path separators.
Keep empty segments except that `/` gives `[]`. Don't decode again.
At most 8192 ASCII bytes, 128 segments and 128 query pairs.

```
Http.parse_target(~method = Http.Get, ~target = "/a%20b/") ==
  Ok(Http.request(~method = Http.Get, ~path = ["a b", ""]))
Http.parse_target(~method = Http.Get, ~target = "/..") == Err(Http.InvalidTarget)
```

## `request`

```midnite
fun request(~method : Method, ~path : List<String>) : Request
```

Make a request for a test from a method and decoded path segments.
Use `parse_target` instead when testing the spelling on the wire.

```
Http.request(~method = Http.Get, ~path = []).body == ""
```

## `response_headers`

```midnite
fun response_headers(lines : List<Pair<String, String>>) : Result<Headers, HeaderError>
```

Check response fields. Values must be printable ASCII or horizontal tabs.
Leave framing, connection control, host and content coding to the server.
It checks the whole answer before writing.

```
Http.response_headers([Pair("Content-Length", "1")]) == Err(Http.ManagedHeader)
```

## `values`

```midnite
fun values(collection : Headers, ~name : String) : List<String>
```

All the values with this name, ignoring ASCII case. Match on `[value]`
to require exactly one.

```
Http.values(Http.ok("Hi").headers, ~name = "Content-Type") == ["text/plain; charset=utf-8"]
```

## `with_header`

```midnite
fun with_header(response : Response, ~name : String, ~value : String) : Result<Response, HeaderError>
```

Append one response header. Doesn't overwrite an earlier value.

```
Http.with_header(Http.ok(""), ~name = "Content-Type", ~value = "x") == Err(Http.RepeatedHeader)
```

## `with_json_body`

```midnite
fun with_json_body(req : Request, ~value : Json.Value) : Request
```

Replace the request body and any Content-Type with compact JSON and
`application/json`.

```
(let
   req = Http.request(~method = Http.Post, ~path = [])
     |> Http.with_json_body(~value = Json.Null)
 in req.body) == "null"
```
