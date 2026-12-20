# Clock

Read the wall clock.

Write `import Clock`. `midnite run` supplies the clock to command-line
programs. Use a `handle` to supply a known time in a test.

- `Read`: Ask for the current time. Holding a clock-reading function doesn't read the clock.
- `now`: Milliseconds since 1970-01-01 00:00:00 UTC, the Unix epoch. The wall clock can move backwards. Use `Task.sleep` or `Task.timeout` to wait for a duration.

## `Read`

```midnite
effect Read =
  fun now() : Int
end
```

Ask for the current time. Holding a clock-reading function doesn't
read the clock.

```
let read = Clock.now in handle read() with | Clock.now() -> 42 end == 42
```

## `now`

```midnite
fun now() uses Read : Int
```

Milliseconds since 1970-01-01 00:00:00 UTC, the Unix epoch.
The wall clock can move backwards. Use `Task.sleep` or `Task.timeout`
to wait for a duration.

To get an instant, import `Timestamp` and write
`Clock.now() |> Timestamp.from_unix_milliseconds()`. A handler can
supply any `Int`, even one outside the range of `Timestamp`.

```
handle Clock.now() div 1000 with | Clock.now() -> 2500 end == 2
```
