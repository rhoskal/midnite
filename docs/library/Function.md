# Function

Functions to pass to other functions.

Write `import Function` or `import Function exposing (identity)`.

**1 stable** · Since 0.1.0

- `identity`: Return `value` unchanged.

## `identity`

```midnite
fun identity(value : a) : a
```

Return `value` unchanged.

Pass `identity` to `List.filter_map` to keep the values inside `Some`
and discard `None` when the list already contains options.

**Example**

```midnite
Function.identity("hello") == "hello"
List.filter_map([Some(1), None, Some(3)], Function.identity) == [1, 3]
```

**Stable** · Since 0.1.0
