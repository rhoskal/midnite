# File

Directories and UTF-8 text files.

Write `import File` to use this module. `midnite run` grants no file
access by default. Use `--allow-read=PATH` and `--allow-write=PATH`
separately, once for each file or directory tree. Relative paths start
in the working directory of the command. A `handle` can answer the
operations instead, without a grant.

- `Error`: Why an operation failed, with the path as given to it.
- `Read`: List a directory and read files, independently of writing.
- `list`: The names in `directory`, in no particular order.
- `read`: The contents of the file at `path` as UTF-8 text.
- `Write`: Write files, independently of reading.
- `write`: Replace the contents of the file at `path` with `contents` as UTF-8.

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

```
handle File.write("notes", ~contents = "new") with saved = ""
  | File.write(_, text) -> Pair(Ok(Unit), text)
  end == Pair(Ok(Unit), "new")
```
