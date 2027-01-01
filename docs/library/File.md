# File

Inspect paths, list directories and read or write UTF-8 text files.

Write `import File`. `midnite run` grants no file access by default.
Use `--allow-read=PATH` and `--allow-write=PATH` separately, once for
each file or directory tree. Relative paths start in the command's
working directory. A `handle` can answer the operations without a grant.

Use `File.write` to allow replacement, `File.create` to require a new
name, or `File.publish` to keep a new file hidden until it's complete.

**16 stable** · Since 0.1.0

- `Create`: Create new files without replacing existing ones.
- `create`: Write `contents` as UTF-8 to a new file at `path`.
- `CreateError`: Why `File.create` or `File.publish` failed, with the requested path.
- `Error`: Why a file operation failed, with the path as supplied by the caller.
- `Inspect`: Inspect paths without reading files or listing directories.
- `kind`: Whether `path` names a regular file or a directory.
- `Kind`: A regular file or a directory.
- `Publish`: Publish complete files without replacing existing ones.
- `publish`: Write `contents` privately, then give the complete file the name `path`.
- `Read`: List directories and read files without writing to them.
- `list`: The names in `directory`, in no particular order.
- `read`: The contents of the file at `path` as UTF-8 text.
- `Write`: Write files, replacing existing contents if necessary.
- `write`: Create or overwrite the file at `path` with `contents` as UTF-8.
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

**Example**

```midnite
handle File.create("notes", ~contents = "new") with
  | File.create(path, _) -> Err(File.AlreadyExists(path))
  end == Err(File.AlreadyExists("notes"))
```

**Stable** · Since 0.1.0

## `create`

```midnite
fun create(path : String, ~contents : String) uses Create : Result<Unit, CreateError>
```

Write `contents` as UTF-8 to a new file at `path`.

The directory must already exist. No newline is added. If another
writer takes the name first, the result is `Err(File.AlreadyExists(path))`.
There is no need to check first.

The file can be seen before the write finishes. Failure or cancellation
may leave an empty or partly written file. Use `File.publish` instead
if readers must only see the complete file.

**Example**

```midnite
handle File.create("notes", ~contents = "first") with saved = None
  | File.create(_, text) -> Pair(Ok(Unit), Some(text))
  end == Pair(Ok(Unit), Some("first"))
```

**Stable** · Since 0.1.0

## `CreateError`

```midnite
type CreateError =
  | AlreadyExists(String)
  | CannotCreate(Error)
# derives Eq
```

Why `File.create` or `File.publish` failed, with the requested path.

`AlreadyExists` means a file already had that name. `CannotCreate` holds
the usual `Error`, for instance `IsDirectory` for a directory or `Denied`
for a missing write grant. Without a grant the answer is the same whether
the file exists or not.

**Example**

```midnite
File.AlreadyExists("notes") /= File.CannotCreate(File.Denied("notes"))
```

**Stable** · Since 0.1.0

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

Why a file operation failed, with the path as supplied by the caller.

`Denied` includes a missing grant, a refusal by the operating system
and a path the host will not open, such as a symbolic link. Only a
permitted lookup can report `Missing`. `NotDirectory` means a directory
was needed there, `IsDirectory` that a file was needed instead.

`InvalidUtf8` means the contents of a file or a name in a directory
were not UTF-8. `ReadFailed` and `WriteFailed` cover other failures.

**Example**

```midnite
File.Denied("notes") /= File.Missing("notes")
```

**Stable** · Since 0.1.0

## `Inspect`

```midnite
effect Inspect =
  fun kind(path : String) : Result<Kind, Error>
end
```

Inspect paths without reading files or listing directories.

`midnite run` needs `--allow-read` for the path. A handler for `Read`
does not answer `Inspect`.

**Example**

```midnite
handle File.kind("notes") with
  | File.kind(path) -> Err(File.Missing(path))
  end == Err(File.Missing("notes"))
```

**Stable** · Since 0.1.0

## `kind`

```midnite
fun kind(path : String) uses Inspect : Result<Kind, Error>
```

Whether `path` names a regular file or a directory.

A trailing `/` requires a directory. If the name belongs to a regular
file instead, the result is `Err(File.NotDirectory(path))`.

Even `Ok` doesn't guarantee that `File.read` or `File.list` will
succeed. The path can change, and the host may allow inspection
but refuse a read.

**Example**

```midnite
handle File.kind("image.png") with
  | File.kind(_) -> Ok(File.Regular)
  end == Ok(File.Regular)
```

**Stable** · Since 0.1.0

## `Kind`

```midnite
type Kind =
  | Regular
  | Directory
# derives Eq
```

A regular file or a directory.

A regular file can contain binary data. Its kind doesn't tell you
whether `File.read` can decode it as UTF-8.

**Example**

```midnite
File.Regular /= File.Directory
```

**Stable** · Since 0.1.0

## `Publish`

```midnite
effect Publish =
  fun publish(path : String, ~contents : String) : Result<Unit, CreateError>
end
```

Publish complete files without replacing existing ones.

`midnite run` needs `--allow-write` but not `--allow-read` for the
destination. A handler for `Write` or `Create` does not answer `Publish`.

**Example**

```midnite
handle File.publish("notes", ~contents = "new") with
  | File.publish(path, _) -> Err(File.AlreadyExists(path))
  end == Err(File.AlreadyExists("notes"))
```

**Stable** · Since 0.1.0

## `publish`

```midnite
fun publish(path : String, ~contents : String) uses Publish : Result<Unit, CreateError>
```

Write `contents` privately, then give the complete file the name `path`.

The directory must already exist. As with `File.create`, the text
is UTF-8 with no added newline. If another writer takes the name
first, the result is `Err(File.AlreadyExists(path))`.

If the host or file system cannot publish this way, the result is
`Err(File.CannotCreate(File.WriteFailed(path)))`, not a less safe write.
Cancellation does not undo publication. Success does not guarantee
that the file will survive a system crash.

**Example**

```midnite
handle File.publish("notes", ~contents = "first") with saved = None
  | File.publish(_, text) -> Pair(Ok(Unit), Some(text))
  end == Pair(Ok(Unit), Some("first"))
```

**Stable** · Since 0.1.0

## `Read`

```midnite
effect Read =
  fun list(directory : String) : Result<List<String>, Error>
  fun read(path : String) : Result<String, Error>
end
```

List directories and read files without writing to them.

`midnite run` needs `--allow-read` for the path. A handler for
`File.Read` answers both `File.list` and `File.read`.

**Example**

```midnite
handle File.read("notes") with
  | File.list(_) -> Ok([])
  | File.read(path) -> Err(File.Missing(path))
  end == Err(File.Missing("notes"))
```

**Stable** · Since 0.1.0

## `list`

```midnite
fun list(directory : String) uses Read : Result<List<String>, Error>
```

The names in `directory`, in no particular order.

These are names, not paths. The list includes directories and hidden
names, but not `.` or `..`. The call doesn't descend into subdirectories.
A name that isn't UTF-8 gives `Err(File.InvalidUtf8(directory))`.

**Example**

```midnite
handle File.list("src") with
  | File.list(_) -> Ok(["Main.nite"])
  | File.read(path) -> Err(File.Denied(path))
  end == Ok(["Main.nite"])
```

**Stable** · Since 0.1.0

## `read`

```midnite
fun read(path : String) uses Read : Result<String, Error>
```

The contents of the file at `path` as UTF-8 text.

Nothing is removed, not even a byte order mark or a final newline.
Invalid UTF-8 gives `Err(File.InvalidUtf8(path))`.

**Example**

```midnite
handle File.read("notes") with
  | File.list(_) -> Ok(["notes"])
  | File.read(_) -> Ok("one\ntwo\n")
  end == Ok("one\ntwo\n")
```

**Stable** · Since 0.1.0

## `Write`

```midnite
effect Write =
  fun write(path : String, ~contents : String) : Result<Unit, Error>
end
```

Write files, replacing existing contents if necessary.

`midnite run` needs `--allow-write` but not `--allow-read` for the
destination. `File.Create` and `File.Publish` are separate effects.

**Example**

```midnite
handle File.write("notes", ~contents = "new") with
  | File.write(path, _) -> Err(File.Denied(path))
  end == Err(File.Denied("notes"))
```

**Stable** · Since 0.1.0

## `write`

```midnite
fun write(path : String, ~contents : String) uses Write : Result<Unit, Error>
```

Create or overwrite the file at `path` with `contents` as UTF-8.

The directory must already exist. No newline is added. A failed
write may have changed the file. Use `File.create` or `File.publish`
instead to leave an existing file untouched.

**Example**

```midnite
handle File.write("notes", ~contents = "new") with saved = ""
  | File.write(_, text) -> Pair(Ok(Unit), text)
  end == Pair(Ok(Unit), "new")
```

**Stable** · Since 0.1.0

## `describe`

```midnite
fun describe(error : Error) : String
```

A short explanation of an error, without the path.

Use this text for display. To decide how to recover, match on the
`File.Error` instead.

**Example**

```midnite
File.describe(File.Denied("notes")) == "permission denied"
File.describe(File.Missing("notes")) == "no such file or directory"
File.describe(File.NotDirectory("notes")) == "not a directory"
File.describe(File.IsDirectory("src")) == "expected a file, not a directory"
File.describe(File.InvalidUtf8("notes")) == "invalid UTF-8"
File.describe(File.ReadFailed("notes")) == "read failed"
File.describe(File.WriteFailed("notes")) == "write failed"
```

**Stable** · Since 0.1.0

## `error_path`

```midnite
fun error_path(error : Error) : String
```

The path in an error, exactly as supplied to the operation.

Nothing is escaped. Choose how to display the path before adding the
explanation from `File.describe`.

**Example**

```midnite
File.error_path(File.Missing("./notes")) == "./notes"
File.error_path(File.Denied("a\nb")) == "a\nb"
```

**Stable** · Since 0.1.0
