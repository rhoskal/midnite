# Unit

A result that carries no data.

Every file has the type `Unit` and its one value, `Unit`, without an
import. Use `Result<Unit, error>` for an operation that can fail but
returns no data on success.

**1 stable** · Since 0.1.0

- `Unit`: The only value of this type is `Unit`.

## `Unit`

```midnite
type Unit = Unit
# derives Eq
```

The only value of this type is `Unit`.

In a `let`, `Unit = expression` checks that the whole answer is `Unit`.
An `Option<Unit>` or a `Result<Unit, error>` still has two cases.

**Example**

```midnite
Some(Unit) /= None
let Unit = Unit in True
```

**Stable** · Since 0.1.0
