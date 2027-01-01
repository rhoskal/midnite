# Char

Convert and classify individual Unicode characters.

A `Char` is one Unicode scalar value. Characters compare by that value,
not by alphabetical order in a particular language.

**4 stable** · Since 0.1.0

- `digit?`: Whether `char` is an ASCII digit from `'0'` through `'9'`.
- `to_int`: The Unicode scalar value of `char` as an `Int`.
- `to_string`: A string containing just `char`.
- `whitespace?`: Whether `char` is one of the 25 Unicode `White_Space` characters.

## `digit?`

```midnite
fun digit?(char : Char) : Bool
```

Whether `char` is an ASCII digit from `'0'` through `'9'`.

**Example**

```midnite
Char.digit?('7')
not Char.digit?('x')
```

**Stable** · Since 0.1.0

## `to_int`

```midnite
fun to_int(char : Char) : Int
```

The Unicode scalar value of `char` as an `Int`.

`Int.to_char` converts back.

**Example**

```midnite
Char.to_int('a') == 97
Char.to_int('\u{1F600}') == 128512
```

**Stable** · Since 0.1.0

## `to_string`

```midnite
fun to_string(char : Char) : String
```

A string containing just `char`.

**Example**

```midnite
Char.to_string('a') == "a"
```

**Stable** · Since 0.1.0

## `whitespace?`

```midnite
fun whitespace?(char : Char) : Bool
```

Whether `char` is one of the 25 Unicode `White_Space` characters.

These are the characters `String.trim` removes, including non-breaking
spaces, tabs and line breaks.

**Example**

```midnite
Char.whitespace?(' ')
Char.whitespace?('\n')
Char.whitespace?('\u{A0}')
not Char.whitespace?('a')
```

**Stable** · Since 0.1.0
