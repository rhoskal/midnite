# Debug

Inspect values during development.

Write `import Debug`. The text can change and can include sensitive
data. Use a dedicated formatter for storage or display to users.

- `Inspectable`: A value that can be shown for debugging. Ordinary data gets a printer automatically. An opaque type shows just its name, like `<Map.Map>`, unless its module supplies a view with `implement Debug.Inspectable`.
- `to_string`: Show constructors and their fields, quoting strings and characters. Functions show as `<function>` without being called. After 16,384 characters, any remaining text is replaced with `…`.

## `Inspectable`

```midnite
constraint Inspectable<a> =
  fun to_string(value : a) : String
end
```

A value that can be shown for debugging. Ordinary data gets a printer
automatically. An opaque type shows just its name, like `<Map.Map>`,
unless its module supplies a view with `implement Debug.Inspectable`.

```
(let
   fun show(x : a) : String where a : Debug.Inspectable = Debug.to_string(x)
 in show(Some([1, 2])) == "Some([1, 2])")
Debug.to_string(Map.from_list([Pair("one", 1)])) == "<Map.Map>"
Debug.to_string(Date.parse("2025-12-31")) == "Ok(2025-12-31)"
```

## `to_string`

```midnite
fun to_string(value : a) : String where a : Inspectable
```

Show constructors and their fields, quoting strings and characters.
Functions show as `<function>` without being called. After 16,384
characters, any remaining text is replaced with `…`.

This computes a string even in a built program. It doesn't write it.
To print it in a command-line action, call
`Console.write_line(Debug.to_string(value))` and handle the result.

```
Debug.to_string("a\nb") == "\"a\\nb\""
List.map(['A', 'B'], Debug.to_string) == ["'A'", "'B'"]
Debug.to_string(Json.int(42)) == "Number(42)"
Debug.to_string(Console.read_line) == "<function>"
```
