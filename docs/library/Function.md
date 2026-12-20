# Function

Functions to pass to other functions.

Write `import Function` or `import Function exposing (identity)`.

- `identity`: Give back the argument unchanged. For instance, when the elements already are `Option`s, `List.filter_map` needs no conversion.

## `identity`

```midnite
fun identity(value : a) : a
```

Give back the argument unchanged. For instance, when the elements
already are `Option`s, `List.filter_map` needs no conversion.

```
Function.identity("hello") == "hello"
List.filter_map([Some(1), None, Some(3)], Function.identity) == [1, 3]
```
