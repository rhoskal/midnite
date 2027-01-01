# Console

Read and write lines of UTF-8 text on the console.

Write `import Console` to use this module. `midnite run` supplies the
operations to a command-line program. A `handle` can answer them instead.

**5 stable** · Since 0.1.0

- `Error`: Why an operation on the console failed.
- `Read`: Read from standard input.
- `read_line`: Read the next line of UTF-8 text without its final `\n` or `\r\n`.
- `Write`: Write to standard output.
- `write_line`: Write `text` followed by a newline to standard output.

## `Error`

```midnite
type Error =
  | EndOfInput
  | InvalidUtf8
  | ReadFailed
  | OutputClosed
  | WriteFailed
# derives Eq
```

Why an operation on the console failed.

`EndOfInput` means there is no line left. `InvalidUtf8` means a line
was not UTF-8. That line has been consumed. `ReadFailed` is any other
failure to read.

`OutputClosed` means the output is closed, for instance because the
reader of a pipe has finished. `WriteFailed` is any other failure to
write. A failed write may already have written part of the text.

**Example**

```midnite
Console.OutputClosed /= Console.WriteFailed
```

**Stable** · Since 0.1.0

## `Read`

```midnite
effect Read =
  fun read_line() : Result<String, Error>
end
```

Read from standard input.

Reading is independent of writing. A handler can supply the input and
leave the output to the caller.

**Example**

```midnite
handle Console.read_line() with
  | Console.read_line() -> Ok("Ada")
  end == Ok("Ada")
```

**Stable** · Since 0.1.0

## `read_line`

```midnite
fun read_line() uses Read : Result<String, Error>
```

Read the next line of UTF-8 text without its final `\n` or `\r\n`.

A blank line gives `Ok("")`. The last line needs no newline. Once
no text remains, the result is `Err(Console.EndOfInput)`.

A lone `\r` and a byte order mark are part of the text. An invalid
line gives `Err(Console.InvalidUtf8)` and leaves the next line unread.

**Example**

```midnite
handle Console.read_line() with
  | Console.read_line() -> Err(Console.EndOfInput)
  end /= Ok("")
```

**Stable** · Since 0.1.0

## `Write`

```midnite
effect Write =
  fun write_line(text : String) : Result<Unit, Error>
end
```

Write to standard output.

A handler can record what would have been written without writing it.

**Example**

```midnite
handle Console.write_line("hi") with lines = []
  | Console.write_line(text) -> Pair(Ok(Unit), text :: lines)
  end == Pair(Ok(Unit), ["hi"])
```

**Stable** · Since 0.1.0

## `write_line`

```midnite
fun write_line(text : String) uses Write : Result<Unit, Error>
```

Write `text` followed by a newline to standard output.

Concurrent writes don't interleave. A failed write may already have
written part of the line.

**Example**

```midnite
handle Console.write_line("hi") with
  | Console.write_line(_) -> Err(Console.OutputClosed)
  end == Err(Console.OutputClosed)
```

**Stable** · Since 0.1.0
