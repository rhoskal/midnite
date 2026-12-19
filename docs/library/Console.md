# Console

Lines of text on the console.

Write `import Console` to use this module. `midnite run` supplies the
operations to a command-line program. A `handle` can answer them instead.

- `Error`: Why an operation on the console failed.
- `Write`: Write to standard output.
- `write_line`: Write `text` followed by a newline, or give the reason the write failed.

## `Error`

```midnite
type Error =
  | OutputClosed
  | WriteFailed
```

Why an operation on the console failed.

`OutputClosed` means the output is closed, for instance because the
reader of a pipe has finished. `WriteFailed` is any other failure to
write. A failed write may already have written part of the text.

```
Console.OutputClosed /= Console.WriteFailed
```

## `Write`

```midnite
effect Write =
  fun write_line(text : String) : Result<Unit, Error>
end
```

Write to standard output.

A handler can record what would have been written without writing it.

```
handle Console.write_line("hi") with lines = []
  | Console.write_line(text) -> Pair(Ok(Unit), text :: lines)
  end == Pair(Ok(Unit), ["hi"])
```

## `write_line`

```midnite
fun write_line(text : String) uses Write : Result<Unit, Error>
```

Write `text` followed by a newline, or give the reason the write failed.

```
handle Console.write_line("hi") with
  | Console.write_line(_) -> Err(Console.OutputClosed)
  end == Err(Console.OutputClosed)
```
