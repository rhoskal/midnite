# Unit

One value for an answer that carries no data.

Every file has the type `Unit` and its one value, `Unit`, without an
import. A function that can fail but has nothing to give back when it
succeeds can return a `Result<Unit, error>`.

- `Unit`: The only value of this type is `Unit`.

## `Unit`

```midnite
type Unit = Unit
# derives Eq
```

The only value of this type is `Unit`.

In a `let`, `Unit = expression` checks that the whole answer is `Unit`.
An `Option<Unit>` or a `Result<Unit, error>` still has two cases.

```
Some(Unit) /= None
let Unit = Unit in True
```
