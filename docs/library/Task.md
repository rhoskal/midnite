# Task

Run jobs concurrently, wait for results and handle cancellation.

A job is an ordinary function. Pass `File.read` to `Task.map`, or
`fn () -> File.read(path)` to `Task.both`. Making a function does not
start a job. When a call returns, none of the jobs it started is still
running, even after a timeout. Write `import Task` to use this module.

**10 stable** · Since 0.1.0

- `Concurrent`: The scheduler that runs jobs together.
- `Wait`: Wait for a duration without requiring `Task.Concurrent`.
- `sleep`: Wait for `milliseconds` without holding up other jobs.
- `both`: Run `left` and `right` concurrently and pair their results in that order.
- `ensure`: Run `cleanup` when `job` stops and return the result of `job`.
- `map`: Apply `f` concurrently to the elements of `list`, preserving result order.
- `race`: Return the first result from `left` or `right`, even an `Err` or `None`.
- `simulate`: Run `job` with a deterministic scheduler and simulated time.
- `timeout`: Return `Some(result)` if `job` finishes before the timeout, or `None` otherwise.
- `yield`: Give other jobs a turn and let cancellation take effect.

## `Concurrent`

```midnite
foreign effect Concurrent
```

The scheduler that runs jobs together.

`midnite run` supplies it to a command. For a pure computation use
`Task.simulate`. There are no operations of this group to answer with
`handle`.

**Example**

```midnite
Task.simulate(fn () -> Task.both(fn () -> 1, fn () -> 2)) == Pair(1, 2)
```

**Stable** · Since 0.1.0

## `Wait`

```midnite
effect Wait =
  fun sleep(~milliseconds : Int) : Unit
end
```

Wait for a duration without requiring `Task.Concurrent`.

A handler for `Task.sleep` also controls the wait in `Task.timeout`.

**Example**

```midnite
handle Task.sleep(~milliseconds = 100) with | Task.sleep(_) -> Unit end == Unit
```

**Stable** · Since 0.1.0

## `sleep`

```midnite
fun sleep(~milliseconds : Int) uses Wait : Unit
```

Wait for `milliseconds` without holding up other jobs.

A value of zero or less asks for no delay. Under `Task.simulate`
it puts the job at the back of the ready queue.

**Example**

```midnite
Task.simulate(fn () -> Task.sleep(~milliseconds = 100)) == Unit
```

**Stable** · Since 0.1.0

## `both`

```midnite
fun both(left : () uses e -> a, right : () uses e -> b) uses Concurrent, e : Pair<a, b>
```

Run `left` and `right` concurrently and pair their results in that order.

Wait for both jobs, whichever finishes first. An `Err` is a result
like any other and doesn't cancel the other job.

**Example**

```midnite
Task.simulate(fn () -> Task.both(fn () -> "a", fn () -> 2)) == Pair("a", 2)
```

**Stable** · Since 0.1.0

## `ensure`

```midnite
fun ensure(job : () uses e -> a, ~cleanup : () uses e -> Unit) uses e : a
```

Run `cleanup` when `job` stops and return the result of `job`.

Once the job starts, cleanup runs once on success, cancellation or
runtime failure. Nested cleanups run inside out. Cancellation waits
for cleanup rather than interrupting it, so keep cleanup short.

**Example**

```midnite
Task.simulate(fn () -> Task.ensure(fn () -> 42, ~cleanup = Task.yield)) == 42
```

**Stable** · Since 0.1.0

## `map`

```midnite
fun map(list : List<a>, f : (a) uses e -> b, ~limit : Int) uses Concurrent, e : List<b>
```

Apply `f` concurrently to the elements of `list`, preserving result order.

Start calls in list order, with up to `limit` in progress at once.
A slot becomes free when the call finishes, including its cleanup.
The limit counts calls to `f`, not their children. A limit of one or
less runs one call at a time.

**Example**

```midnite
Task.simulate(fn () -> Task.map([3, 1], Int.to_string, ~limit = 2)) == ["3", "1"]
```

**Stable** · Since 0.1.0

## `race`

```midnite
fun race(left : () uses e -> a, right : () uses e -> a) uses Concurrent, e : a
```

Return the first result from `left` or `right`, even an `Err` or `None`.

Cancel the other job and wait for it to stop before returning.
Cancellation doesn't undo work already done. Don't rely on which job
wins a tie outside `Task.simulate`.

**Example**

```midnite
let fun slow() = let Unit = Task.sleep(~milliseconds = 10) in 1 in
  Task.simulate(fn () -> Task.race(slow, fn () -> 2)) == 2
```

**Stable** · Since 0.1.0

## `simulate`

```midnite
fun simulate(job : () uses Concurrent, Wait -> a) : a
```

Run `job` with a deterministic scheduler and simulated time.

The simulation supplies `Task.Concurrent` and `Task.Wait` without
waiting for real time. Handle other effects inside `job`.

Ready jobs take turns in queue order, starting on the left. When none
is ready, time advances to the next timer. Timers due together wake in
the order they were set. `Task.timeout` starts its wait first.

**Example**

```midnite
let fun job() = Task.sleep(~milliseconds = 5) in
  Task.simulate(fn () -> Task.timeout(job, ~milliseconds = 5)) == None
```

**Stable** · Since 0.1.0

## `timeout`

```midnite
fun timeout(job : () uses e -> a, ~milliseconds : Int) uses Concurrent, Wait, e : Option<a>
```

Return `Some(result)` if `job` finishes before the timeout, or `None` otherwise.

With zero or fewer milliseconds the job never starts. Otherwise the
job races `Task.sleep` under the caller's handlers.

If the wait finishes first, the job is cancelled. Returning can take
longer than the timeout: the job must reach a point where it can stop,
and its cleanup has to finish.

**Example**

```midnite
Task.simulate(fn () -> Task.timeout(fn () -> 42, ~milliseconds = 5)) == Some(42)
Task.simulate(fn () -> Task.timeout(fn () -> 1 div 0, ~milliseconds = 0)) == None
let fun slow() = Task.sleep(~milliseconds = 10) in
  Task.simulate(fn () -> Task.timeout(slow, ~milliseconds = 5)) == None
```

**Stable** · Since 0.1.0

## `yield`

```midnite
fun yield() uses Concurrent : Unit
```

Give other jobs a turn and let cancellation take effect.

Use this in a long computation that doesn't otherwise stop to wait.

**Example**

```midnite
Task.simulate(Task.yield) == Unit
```

**Stable** · Since 0.1.0
