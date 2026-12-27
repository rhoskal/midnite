# Env

Read individual environment variables.

Write `import Env`. Under `midnite run`, grant access by name with
`--allow-env=NAME`. Repeat the flag for more names. Nothing is granted
by default. A `handle` can supply values without any grants.

- `Error`: Why a read failed, with the name requested. `Denied` says nothing about whether the variable is set. `Missing` means it isn't set. `InvalidUtf8` means its value isn't UTF-8 text.
- `Read`: Read from the environment without changing it.
- `get`: The value of `name`, exactly as set. An empty value gives `Ok("")`, not `Err(Env.Missing(name))`.

## `Error`

```midnite
type Error =
  | Denied(String)
  | Missing(String)
  | InvalidUtf8(String)
# derives Eq
```

Why a read failed, with the name requested. `Denied` says nothing about
whether the variable is set. `Missing` means it isn't set. `InvalidUtf8`
means its value isn't UTF-8 text.

```
Env.Denied("PORT") /= Env.Missing("PORT")
```

## `Read`

```midnite
effect Read =
  fun get(name : String) : Result<String, Error>
end
```

Read from the environment without changing it.

```
handle Env.get("PORT") with
  | Env.get(name) -> Err(Env.Denied(name))
  end == Err(Env.Denied("PORT"))
```

## `get`

```midnite
fun get(name : String) uses Read : Result<String, Error>
```

The value of `name`, exactly as set. An empty value gives `Ok("")`,
not `Err(Env.Missing(name))`.

```
handle Env.get("PORT") with
  | Env.get(_) -> Ok("8080")
  end == Ok("8080")
```
