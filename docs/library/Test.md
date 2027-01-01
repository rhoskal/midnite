# Test

Check conditions and compare test results with expected values.

Put a module such as `CounterTest` in `test/CounterTest.nite` and list its
tests in the header. Each test is a pure function taking no arguments.
`midnite test` calls each one and reports the ones that don't pass.

```midnite
module CounterTest exposing (counts_items)

import Test

fun counts_items() =
  List.length([1, 2, 3]) |> Test.equal(~expected = 3)
```

**3 stable** · Since 0.1.0

- `Check`: The result of one test.
- `equal`: Check that `actual` equals `expected` using `==`.
- `expect`: Check a condition and report `message` if it is `False`.

## `Check`

```midnite
type Check<a> =
  | Pass
  | Fail(String)
  | Different(actual : a, expected : a)
# derives Eq where a : Eq
```

The result of one test.

A `Fail` explains what went wrong. A `Different` holds the two values so
the runner can show them without computing either one again. The type `a`
must be known for a test, even one returning just `Pass` or `Fail`: give
it a result type such as `Test.Check<Unit>`.

**Example**

```midnite
Test.equal([1], ~expected = [2]) == Test.Different(actual = [1], expected = [2])
```

**Stable** · Since 0.1.0

## `equal`

```midnite
fun equal(actual : a, ~expected : a) : Check<a> where a : Eq
```

Check that `actual` equals `expected` using `==`.

For large values, the runner looks for a differing part to show. It
shows opaque values by type, so compare public observations for more detail.

**Example**

```midnite
Test.equal(Some(2), ~expected = Some(2)) == Test.Pass
```

**Stable** · Since 0.1.0

## `expect`

```midnite
fun expect(condition : Bool, ~message : String) : Check<Bool>
```

Check a condition and report `message` if it is `False`.

The runner shortens long messages. Put the reason first.

**Example**

```midnite
Test.expect(3 > 0, ~message = "not positive") == Test.Pass
Test.expect(False, ~message = "no reply") == Test.Fail("no reply")
```

**Stable** · Since 0.1.0
