# Task

Run jobs together and wait for them to finish.

A job is an ordinary function. Pass `File.read` to `Task.map`, or
`fn () -> File.read(path)` to `Task.both`. Making a function does not
start a job. When a call returns, none of the jobs it started is still
running, even after a timeout. Write `import Task` to use this module.

- `Concurrent`: The scheduler that runs jobs together.
- `Wait`: Waiting for a length of time. Waiting alone needs no `Task.Concurrent`.
- `sleep`: Wait for `milliseconds` without holding up other jobs. A value of zero or less asks for no delay.
- `both`: Call `left` and `right` concurrently. Give their answers in that order, whichever finished first. An `Err` is an answer like any other.
- `ensure`: Call `job`, then `cleanup`, and give the answer of `job`. Once the job starts, cleanup runs once even on cancellation. An enclosing cancellation waits for cleanup rather than interrupting it. Keep cleanup short.
- `map`: Apply `f` to each element, with up to `limit` calls in progress at once. A limit of one or less takes one at a time. Give the answers in list order, not necessarily the order of the operations that produced them.
- `race`: Give the first answer from `left` and `right`, even an `Err` or `None`. Cancel the other job and wait for it to stop before returning. It may have done some work already. Cancellation does not undo it.
- `simulate`: Run `job` with a deterministic scheduler and simulated time. Answer any other operations inside the job. Nothing waits for real time.
- `timeout`: Give `Some` of the answer if `job` finishes before the wait, or cancel the job and give `None`. With zero or fewer milliseconds the job never starts. The wait uses `Task.sleep` with the caller's handlers.
- `yield`: Give other jobs a turn. In a long computation that does not wait for anything else, `Task.yield()` also gives cancellation a chance to stop it.

## `Concurrent`

```midnite
foreign effect Concurrent
```

The scheduler that runs jobs together.

`midnite run` supplies it to a command. For a pure computation use
`Task.simulate`. There are no operations of this group to answer with
`handle`.

```
Task.simulate(fn () -> Task.both(fn () -> 1, fn () -> 2)) == Pair(1, 2)
```

## `Wait`

```midnite
effect Wait =
  fun sleep(~milliseconds : Int) : Unit
end
```

Waiting for a length of time. Waiting alone needs no `Task.Concurrent`.

```
handle Task.sleep(~milliseconds = 100) with | Task.sleep(_) -> Unit end == Unit
```

## `sleep`

```midnite
fun sleep(~milliseconds : Int) uses Wait : Unit
```

Wait for `milliseconds` without holding up other jobs. A value of
zero or less asks for no delay.

```
Task.simulate(fn () -> Task.sleep(~milliseconds = 100)) == Unit
```

## `both`

```midnite
fun both(left : () uses e -> a, right : () uses e -> b) uses Concurrent, e : Pair<a, b>
```

Call `left` and `right` concurrently. Give their answers in that order,
whichever finished first. An `Err` is an answer like any other.

```
Task.simulate(fn () -> Task.both(fn () -> "a", fn () -> 2)) == Pair("a", 2)
```

## `ensure`

```midnite
fun ensure(job : () uses e -> a, ~cleanup : () uses e -> Unit) uses e : a
```

Call `job`, then `cleanup`, and give the answer of `job`. Once the job
starts, cleanup runs once even on cancellation. An enclosing cancellation
waits for cleanup rather than interrupting it. Keep cleanup short.

```
Task.simulate(fn () -> Task.ensure(fn () -> 42, ~cleanup = Task.yield)) == 42
```

## `map`

```midnite
fun map(list : List<a>, f : (a) uses e -> b, ~limit : Int) uses Concurrent, e : List<b>
```

Apply `f` to each element, with up to `limit` calls in progress at once.
A limit of one or less takes one at a time. Give the answers in list
order, not necessarily the order of the operations that produced them.

```
Task.simulate(fn () -> Task.map([3, 1], Int.to_string, ~limit = 2)) == ["3", "1"]
```

## `race`

```midnite
fun race(left : () uses e -> a, right : () uses e -> a) uses Concurrent, e : a
```

Give the first answer from `left` and `right`, even an `Err` or `None`.
Cancel the other job and wait for it to stop before returning. It may
have done some work already. Cancellation does not undo it.

```
let fun slow() = let Unit = Task.sleep(~milliseconds = 10) in 1 in
  Task.simulate(fn () -> Task.race(slow, fn () -> 2)) == 2
```

## `simulate`

```midnite
fun simulate(job : () uses Concurrent, Wait -> a) : a
```

Run `job` with a deterministic scheduler and simulated time. Answer any
other operations inside the job. Nothing waits for real time.

Ready jobs take turns in queue order, starting on the left. When none
is ready, time advances to the next timer. Timers due together wake in
the order they were set. `Task.timeout` starts its wait first.

```
let fun job() = Task.sleep(~milliseconds = 5) in
  Task.simulate(fn () -> Task.timeout(job, ~milliseconds = 5)) == None
```

## `timeout`

```midnite
fun timeout(job : () uses e -> a, ~milliseconds : Int) uses Concurrent, Wait, e : Option<a>
```

Give `Some` of the answer if `job` finishes before the wait, or cancel
the job and give `None`. With zero or fewer milliseconds the job never
starts. The wait uses `Task.sleep` with the caller's handlers.

This is not a bound on the time it takes to return. A job needs to
reach a point where it can stop, and its cleanup has to finish.

```
Task.simulate(fn () -> Task.timeout(fn () -> 42, ~milliseconds = 5)) == Some(42)
Task.simulate(fn () -> Task.timeout(fn () -> let assert False in 1, ~milliseconds = 0)) == None
let fun slow() = Task.sleep(~milliseconds = 10) in
  Task.simulate(fn () -> Task.timeout(slow, ~milliseconds = 5)) == None
```

## `yield`

```midnite
fun yield() uses Concurrent : Unit
```

Give other jobs a turn. In a long computation that does not wait for
anything else, `Task.yield()` also gives cancellation a chance to stop it.

```
Task.simulate(Task.yield) == Unit
```
