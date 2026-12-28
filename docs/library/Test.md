# Test

Check the result of a test.

Put a module such as `CounterTest` in `test/CounterTest.nite` and list its
tests in the header. Each test is a pure function taking no arguments.
`midnite test` calls each one and reports the ones that don't pass.

```midnite
module CounterTest exposing (counts_items)

import Test

fun counts_items() =
  List.length([1, 2, 3]) |> Test.equal(~expected = 3)
```

- `Check`: The result of one test.
- `equal`: Check that `actual` equals `expected`, with the same comparison as `==`.
- `equal_by`: Compare the keys but show the original values if they differ. The values themselves don't need `Eq`. Use `Float64.key`, for example, to distinguish negative and positive zero and treat all NaNs alike.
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

```
Test.equal([1], ~expected = [2]) == Test.Different(actual = [1], expected = [2])
```

## `equal`

```midnite
fun equal(actual : a, ~expected : a) : Check<a> where a : Eq
```

Check that `actual` equals `expected`, with the same comparison as `==`.

For large values, the runner looks for a differing part to show. It prints
wide integers, decimals and fractions as numbers. For other opaque values
it shows the type, so compare public observations for more detail.

```
Test.equal(Some(2), ~expected = Some(2)) == Test.Pass
```

## `equal_by`

```midnite
fun equal_by(actual : a, key : (a) -> k, ~expected : a) : Check<a> where k : Eq
```

Compare the keys but show the original values if they differ. The
values themselves don't need `Eq`. Use `Float64.key`, for example, to
distinguish negative and positive zero and treat all NaNs alike.

```
Test.equal_by("RED", String.to_lower, ~expected = "red") == Test.Pass
```

## `expect`

```midnite
fun expect(condition : Bool, ~message : String) : Check<Bool>
```

Check a condition and report `message` if it is `False`.

The runner shortens long messages. Put the reason first.

```
Test.expect(3 > 0, ~message = "not positive") == Test.Pass
Test.expect(False, ~message = "no reply") == Test.Fail("no reply")
```
