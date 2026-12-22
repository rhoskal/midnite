# Char

The number and the `String` of a `Char`, and what kind of character it is.

A `Char` is one character, and the number that Unicode gives it is what
two of them are compared by.

- `digit?`: Whether the character is one of the ten digits from `'0'` to `'9'`.
- `to_int`: The number that Unicode gives the character.
- `to_string`: The `String` of that one character.
- `whitespace?`: Whether the character is white space: one of the 25 that Unicode calls `White_Space`. They are written out here, so the answer never changes.

## `digit?`

```midnite
fun digit?(char : Char) : Bool
```

Whether the character is one of the ten digits from `'0'` to `'9'`.

```
Char.digit?('7')
not Char.digit?('x')
```

## `to_int`

```midnite
fun to_int(char : Char) : Int
```

The number that Unicode gives the character.

```
Char.to_int('a') == 97
Char.to_int('\u{1F600}') == 128512
```

## `to_string`

```midnite
fun to_string(char : Char) : String
```

The `String` of that one character.

```
Char.to_string('a') == "a"
```

## `whitespace?`

```midnite
fun whitespace?(char : Char) : Bool
```

Whether the character is white space: one of the 25 that Unicode calls
`White_Space`. They are written out here, so the answer never changes.

```
Char.whitespace?(' ')
Char.whitespace?('\n')
Char.whitespace?('\u{A0}')
not Char.whitespace?('a')
```
