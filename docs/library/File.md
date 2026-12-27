# File

Directories and UTF-8 text files.

Write `import File` to use this module. `midnite run` grants no file
access by default. Use `--allow-read=PATH` and `--allow-write=PATH`
separately, once for each file or directory tree. Relative paths start
in the working directory of the command. A `handle` can answer the
operations instead, without a grant.

- `Create`: Create new files without replacing existing ones.
- `create`: Write `contents` as UTF-8 to a new file at `path`, without adding a newline.
- `CreateError`: Why `create` or `publish` failed, with the path as given to it.
- `Error`: Why an operation failed, with the path as given to it.
- `Inspect`: Inspect paths without reading files or listing directories.
- `kind`: Whether `path` names a regular file or a directory.
- `Kind`: A regular file or a directory. A regular file can contain binary data.
- `Publish`: Make a complete new file appear all at once, without replacing a file.
- `publish`: Write `contents` privately, then give the complete file the name `path`.
- `Read`: List a directory and read files, independently of writing.
- `list`: The names in `directory`, in no particular order.
- `read`: The contents of the file at `path` as UTF-8 text.
- `Write`: Write files, independently of reading.
- `write`: Replace the contents of the file at `path` with `contents` as UTF-8.
- `describe`: A short explanation of an error, without the path.
- `error_path`: The path in an error, exactly as supplied to the operation.

## `Create`

```midnite
effect Create =
  fun create(path : String, ~contents : String) : Result<Unit, CreateError>
end
```

Create new files without replacing existing ones.

`midnite run` needs `--allow-write` but not `--allow-read` for the
destination. A handler for `Write` does not answer `Create`.

```
handle File.create("notes", ~contents = "new") with
  | File.create(path, _) -> Err(File.AlreadyExists(path))
  end == Err(File.AlreadyExists("notes"))
```

## `create`

```midnite
fun create(path : String, ~contents : String) uses Create : Result<Unit, CreateError>
```

Write `contents` as UTF-8 to a new file at `path`, without adding a newline.

Its directory must already exist. If two creators compete for the same
name, only one can take it. There is no need to check first.

The file can be seen before the write finishes. Failure or cancellation
may leave an empty or partly written file. Use `publish` instead if
readers must only see the complete file.

```
handle File.create("notes", ~contents = "first") with saved = None
  | File.create(_, text) -> Pair(Ok(Unit), Some(text))
  end == Pair(Ok(Unit), Some("first"))
```

## `CreateError`

```midnite
type CreateError =
  | AlreadyExists(String)
  | CannotCreate(Error)
# derives Eq
```

Why `create` or `publish` failed, with the path as given to it.

`AlreadyExists` means a file already had that name. `CannotCreate` holds
the usual `Error`, for instance `IsDirectory` for a directory or `Denied`
for a missing write grant. Without a grant the answer is the same whether
the file exists or not.

```
File.AlreadyExists("notes") /= File.CannotCreate(File.Denied("notes"))
```

## `Error`

```midnite
type Error =
  | Denied(String)
  | Missing(String)
  | NotDirectory(String)
  | IsDirectory(String)
  | InvalidUtf8(String)
  | ReadFailed(String)
  | WriteFailed(String)
# derives Eq
```

Why an operation failed, with the path as given to it.

`Denied` includes a missing grant, a refusal by the operating system
and a path the host will not open, such as a symbolic link. Only a
permitted lookup can report `Missing`. `NotDirectory` means a directory
was needed there, `IsDirectory` that a file was needed instead.

`InvalidUtf8` means the contents of a file or a name in a directory
were not UTF-8. `ReadFailed` and `WriteFailed` cover other failures.

```
File.Denied("notes") /= File.Missing("notes")
```

## `Inspect`

```midnite
effect Inspect =
  fun kind(path : String) : Result<Kind, Error>
end
```

Inspect paths without reading files or listing directories.

`midnite run` needs `--allow-read` for the path. A handler for `Read`
does not answer `Inspect`.

```
handle File.kind("notes") with
  | File.kind(path) -> Err(File.Missing(path))
  end == Err(File.Missing("notes"))
```

## `kind`

```midnite
fun kind(path : String) uses Inspect : Result<Kind, Error>
```

Whether `path` names a regular file or a directory.

A trailing `/` requires a directory. If the name belongs to a regular
file instead, the result is `Err(NotDirectory(path))`.

Even `Ok` doesn't tell you whether `read` or `list` will succeed. The
path can change, and the host may allow inspection but refuse a read.

```
handle File.kind("image.png") with
  | File.kind(_) -> Ok(File.Regular)
  end == Ok(File.Regular)
```

## `Kind`

```midnite
type Kind =
  | Regular
  | Directory
# derives Eq
```

A regular file or a directory. A regular file can contain binary data.

```
File.Regular /= File.Directory
```

## `Publish`

```midnite
effect Publish =
  fun publish(path : String, ~contents : String) : Result<Unit, CreateError>
end
```

Make a complete new file appear all at once, without replacing a file.

`midnite run` needs `--allow-write` but not `--allow-read` for the
destination. A handler for `Write` or `Create` does not answer `Publish`.

```
handle File.publish("notes", ~contents = "new") with
  | File.publish(path, _) -> Err(File.AlreadyExists(path))
  end == Err(File.AlreadyExists("notes"))
```

## `publish`

```midnite
fun publish(path : String, ~contents : String) uses Publish : Result<Unit, CreateError>
```

Write `contents` privately, then give the complete file the name `path`.

The directory must already exist. As with `create`, the text is UTF-8
with no added newline. If another writer takes the name first, the
result is `Err(AlreadyExists(path))`.

If the host or file system cannot publish this way, the result is
`Err(CannotCreate(WriteFailed(path)))`, not a less safe write.
Cancellation does not undo publication. Success does not guarantee
that the file will survive a system crash.

```
handle File.publish("notes", ~contents = "first") with saved = None
  | File.publish(_, text) -> Pair(Ok(Unit), Some(text))
  end == Pair(Ok(Unit), Some("first"))
```

## `Read`

```midnite
effect Read =
  fun list(directory : String) : Result<List<String>, Error>
  fun read(path : String) : Result<String, Error>
end
```

List a directory and read files, independently of writing.

```
handle File.read("notes") with
  | File.list(_) -> Ok([])
  | File.read(path) -> Err(File.Missing(path))
  end == Err(File.Missing("notes"))
```

## `list`

```midnite
fun list(directory : String) uses Read : Result<List<String>, Error>
```

The names in `directory`, in no particular order.

These are names, not paths. The list includes directories and hidden
names, but not `.` or `..`. It does not list subdirectories in turn.

```
handle File.list("src") with
  | File.list(_) -> Ok(["Main.nite"])
  | File.read(path) -> Err(File.Denied(path))
  end == Ok(["Main.nite"])
```

## `read`

```midnite
fun read(path : String) uses Read : Result<String, Error>
```

The contents of the file at `path` as UTF-8 text.

Nothing is removed, not even a byte order mark or a final newline.

```
handle File.read("notes") with
  | File.list(_) -> Ok(["notes"])
  | File.read(_) -> Ok("one\ntwo\n")
  end == Ok("one\ntwo\n")
```

## `Write`

```midnite
effect Write =
  fun write(path : String, ~contents : String) : Result<Unit, Error>
end
```

Write files, independently of reading.

```
handle File.write("notes", ~contents = "new") with
  | File.write(path, _) -> Err(File.Denied(path))
  end == Err(File.Denied("notes"))
```

## `write`

```midnite
fun write(path : String, ~contents : String) uses Write : Result<Unit, Error>
```

Replace the contents of the file at `path` with `contents` as UTF-8.

Create the file if it is missing. Its directory must already exist.
No newline is added. A failed write may have changed the file.
Use `create` or `publish` instead to leave an existing file untouched.

```
handle File.write("notes", ~contents = "new") with saved = ""
  | File.write(_, text) -> Pair(Ok(Unit), text)
  end == Pair(Ok(Unit), "new")
```

## `describe`

```midnite
fun describe(error : Error) : String
```

A short explanation of an error, without the path.

Use this text for display. To decide how to recover, match on the
`Error` instead.

```
File.describe(File.Denied("notes")) == "permission denied"
File.describe(File.Missing("notes")) == "no such file or directory"
File.describe(File.NotDirectory("notes")) == "not a directory"
File.describe(File.IsDirectory("src")) == "expected a file, not a directory"
File.describe(File.InvalidUtf8("notes")) == "invalid UTF-8"
File.describe(File.ReadFailed("notes")) == "read failed"
File.describe(File.WriteFailed("notes")) == "write failed"
```

## `error_path`

```midnite
fun error_path(error : Error) : String
```

The path in an error, exactly as supplied to the operation.

Nothing is escaped. Choose how to display the path before adding the
explanation from `describe`.

```
File.error_path(File.Missing("./notes")) == "./notes"
File.error_path(File.Denied("a\nb")) == "a\nb"
```
