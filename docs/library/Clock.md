# Clock

Read the wall clock.

Write `import Clock`. `midnite run` supplies the clock to command-line
programs. Use a `handle` to supply a known time in a test.

**2 stable** · Since 0.1.0

- `Read`: The effect of asking for the current time.
- `now`: Read the wall clock in milliseconds since `1970-01-01T00:00:00Z`.

## `Read`

```midnite
effect Read =
  fun now() : Int
end
```

The effect of asking for the current time.

Passing `Clock.now` as a value doesn't read the clock. Calling it does.

**Example**

```midnite
let read = Clock.now in handle read() with | Clock.now() -> 42 end == 42
```

**Stable** · Since 0.1.0

## `now`

```midnite
fun now() uses Read : Int
```

Read the wall clock in milliseconds since `1970-01-01T00:00:00Z`.

The wall clock can move backwards. Use `Task.sleep` or `Task.timeout`
to wait for a duration.

To get an instant, import `Timestamp` and write
`Clock.now() |> Timestamp.from_unix_milliseconds()`. A handler can
supply any `Int`, even one outside the range of `Timestamp`.

**Example**

```midnite
handle Clock.now() div 1000 with | Clock.now() -> 2500 end == 2
```

**Stable** · Since 0.1.0
