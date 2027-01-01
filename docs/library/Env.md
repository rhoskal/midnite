# Env

Read individual environment variables.

Write `import Env`. Under `midnite run`, grant access by name with
`--allow-env=NAME` for each exact name. Nothing is granted by default.
A `handle` can supply values without any grants.

**3 stable** · Since 0.1.0

- `Error`: Why an environment lookup failed, with the requested name.
- `Read`: Read from the environment without changing it.
- `get`: Read the value of the environment variable `name` exactly as set.

## `Error`

```midnite
type Error =
  | Denied(String)
  | Missing(String)
  | InvalidUtf8(String)
# derives Eq
```

Why an environment lookup failed, with the requested name.

`Denied` says nothing about whether the variable is set. `Missing`
means it isn't set. `InvalidUtf8` means its value isn't UTF-8 text.

**Example**

```midnite
Env.Denied("PORT") /= Env.Missing("PORT")
```

**Stable** · Since 0.1.0

## `Read`

```midnite
effect Read =
  fun get(name : String) : Result<String, Error>
end
```

Read from the environment without changing it.

**Example**

```midnite
handle Env.get("PORT") with
  | Env.get(name) -> Err(Env.Denied(name))
  end == Err(Env.Denied("PORT"))
```

**Stable** · Since 0.1.0

## `get`

```midnite
fun get(name : String) uses Read : Result<String, Error>
```

Read the value of the environment variable `name` exactly as set.

Under `midnite run`, a read without a grant gives `Err(Env.Denied(name))`.
With a grant, an empty value gives `Ok("")` and an unset variable
gives `Err(Env.Missing(name))`.

**Example**

```midnite
handle Env.get("PORT") with
  | Env.get(_) -> Ok("8080")
  end == Ok("8080")
```

**Stable** · Since 0.1.0
