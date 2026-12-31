The first use of apply needs no groups. Its implementation still has to
accept callbacks that need the caller's handlers.

  $ cat > example.nite <<'EOF'
  > fun both(step) =
  >   let
  >     fun inc(n : Int) = n + 1
  >     fun apply(f) = f(1) |> inc()
  >   in Pair(apply(inc), apply(step))
  > main = 0
  > EOF
  $ ./calls.exe example.nite both
  fun both [#2] : ((t1) uses e -> Int) uses e -> Pair.Pair<Int, Int>
    fun inc : (Int) -> Int
    fun apply [#1] : ((t2) uses e -> Int) uses e -> Int
      4:20  value f@4:15 : (t2) uses e -> Int  (handlers, may suspend)
      4:28  fun inc@3:9 : (Int) -> Int  (immediate)
    5:11  fun apply@4:9 [Numeric Int] : ((Int) -> Int) -> Int  (handlers, may suspend)
    5:23  fun apply@4:9 [#2] : ((t1) uses e -> Int) uses e -> Int  (handlers, may suspend)
    5:6  constructor Pair.Pair : (Int, Int) -> Pair.Pair<Int, Int>  (immediate)

The value accepts jobs that can wait. The allowance chosen for the list
must reach the call to job inside the closure. Only simulate itself is
known to answer immediately.

  $ cat > example.nite <<'EOF'
  > import Task
  > runners = [fn (job) -> Task.simulate(fn () -> job() + 1)]
  > fun later() = let Unit = Task.yield() in 41
  > main = List.map(runners, fn (run) -> Pair(run(fn () -> 41), run(later)))
  > EOF
  $ ./calls.exe example.nite runners
  value runners : List<(() uses Task.Concurrent, Task.Wait -> Int) -> Int>
    fn@2:12 : (() uses Task.Concurrent, Task.Wait -> Int) -> Int
      fn@2:38 : () uses Task.Concurrent, Task.Wait -> Int
        2:47  value job@2:16 : () uses Task.Concurrent, Task.Wait -> Int  (handlers, may suspend)
      2:24  fun Task.simulate : (() uses Task.Concurrent, Task.Wait -> Int) -> Int  (immediate)
  $ midnite run example.nite
  [Pair(42, 42)]
  $ ./calls.exe --ordered example.nite runners
  value runners  (immediate)
    %3 = fn(job)  (handlers, may suspend)  captures []
      %2 = fn()  (handlers, may suspend)  captures [job]
        %1 = job()  (handlers, resume [])
        return %1 + 1 [Numeric Int]
      return Task.simulate(%2)  (immediate)
    give [%3]

A restricted arrow doesn't change the entry of the function the value holds.
Through general we still supply handlers. Neither a plain function nor an
initializer can park, even when it has more work. The same apply can also
be called with a callback that waits, and must resume at the addition.

  $ cat > example.nite <<'EOF'
  > fun apply(g : (a) uses e -> Int, x) = g(x) + 1
  > fun inc(n : Int) = n + 1
  > general : ((Int) -> Int, Int) -> Int = apply
  > fun one() = general(inc, 1)
  > fun plain(n) = let a = general(inc, n) b = general(inc, a) in a + b
  > fun outer(n) = plain(n) + n
  > main = Pair(outer(1), general(inc, 1))
  > EOF
  $ ./calls.exe --ordered example.nite one
  fun one()  (immediate)  captures []
    return general(inc, 1)  (handlers, immediate)
  $ ./calls.exe --ordered example.nite plain
  fun plain(n)  (immediate)  captures []
    a = general(inc, n)  (handlers, immediate)
    b = general(inc, a)  (handlers, immediate)
    return a + b [Numeric Int]
  $ ./calls.exe --ordered example.nite main
  value main  (immediate)
    %1 = outer(1)  (immediate)
    %2 = general(inc, 1)  (handlers, immediate)
    give Pair.Pair(%1, %2)  (immediate)
  $ ./calls.exe --ordered example.nite apply
  fun apply(g, x)  (handlers, may suspend)  captures []
    %1 = g(x)  (handlers, resume [])
    return %1 + 1 [Numeric Int]
  $ midnite run example.nite
  Pair(9, 3)

A loop turn can change the types it passes and swap the evidence. Both
orders and their equalities must survive the wait in step.

  $ cat > example.nite <<'EOF'
  > import Task
  > fun swap(x : a, y : b, n : Int, step : (Int) uses e -> Int) uses e : Bool
  >     where a : Comparable, b : Comparable =
  >   if n == 0 then x <= x and y <= y else y |> swap(x, step(n), step)
  > fun later(n) = let Unit = Task.yield() in n - 1
  > main = Task.simulate(fn () -> swap(5, "hello", 1, later))
  > EOF
  $ ./calls.exe example.nite swap
  fun swap [#1, #2, #3, #4] : (t1, t2, Int, (Int) uses e -> Int) uses e -> Bool
    4:54  value step@2:33 : (Int) uses e -> Int  (handlers, may suspend)
    4:46  recur swap@2:5 [#3, #4, #1, #2] : (t2, t1, Int, (Int) uses e -> Int) uses e -> Bool  (handlers, may suspend)
  $ ./calls.exe --ordered example.nite swap
  fun swap [#1, #2, #3, #4](x, y, n, step)  (handlers, may suspend)  captures []
    %1 = n == 0
    if %1
      %2 = x <= x [#1]
      if %2
        return y <= y [#3]
      else
        return %2
    else
      %3 = step(n)  (handlers, resume [x, y, step, #1, #2, #3, #4])
      recur swap [#3, #4, #1, #2](y, x, %3, step)
  $ midnite run example.nite
  True

Once the arm has read rank (not id), neither the whole list nor its head
is needed after find. Only limit survives. The comparison uses the selected
highest-first order, not the primitive order of ranks.

  $ cat > example.nite <<'EOF'
  > import Order
  > import Task
  > type Entry = Entry(id : Int, rank : Int)
  > implement Comparable for Entry = highest_first
  > fun highest_first(x, y) = Order.compare(y.rank, x.rank)
  > fun before(xs : List<Entry>, limit : Entry, find : (Int) uses e -> Entry) uses e : Bool =
  >   match xs with
  >   | x :: _ -> find(x.rank) < limit
  >   | [] -> False
  >   end
  > fun later(n) = let Unit = Task.yield() in Entry(id = 0, rank = n)
  > main =
  >   let xs = [Entry(id = 1, rank = 3)] limit = Entry(id = 0, rank = 2)
  >   in Task.simulate(fn () -> before(xs, limit, later))
  > EOF
  $ ./calls.exe --ordered example.nite before
  fun before(xs, limit, find)  (handlers, may suspend)  captures []
    match xs
    | x :: _
      %1 = x.1
      %2 = find(%1)  (handlers, resume [limit])
      return %2 < limit [$impl$1]
    | []
      return False
  $ midnite run example.nite
  True

The closure keeps the old x and its old encoder. The next turn takes y first.

  $ ./calls.exe --ordered ../cli.t/evidence/functions.nite swap
  fun swap [#3, #4](x, y, n, last)  (immediate)  captures []
    %1 = n == 0
    if %1
      return last()  (handlers, immediate)
    else
      %2 = n - 1 [Numeric Int]
      %3 = fn()  (handlers, may suspend)  captures [x, #3]
        return Codec.encode [#3](x)  (immediate)
      recur swap [#4, #3](y, x, %2, %3)
  $ ./calls.exe --ordered ../cli.t/evidence/functions.nite after_read
  fun after_read [#17](f, x)  (handlers, may suspend)  captures []
    %1 = f()  (handlers, resume [x, #17])
    %2 = Codec.encode [#17](x)  (immediate)
    return Pair.Pair(%1, %2)  (immediate)

The selected function survives both argument calls. inc cannot wait, but its
result is the one local needed on resuming observe.

  $ example() { ./calls.exe --ordered ../Language/Evaluation.nite "$1"; }
  $ example piped
  fun piped(note)  (handlers, may suspend)  captures []
    %1 = choose(note, "first")  (handlers, resume [note])
    %2 = note("input")  (handlers, resume [note, %1])
    %3 = note("extra")  (handlers, resume [%1, %2])
    return %1(%2, %3)  (handlers, forward)
  $ example piped_values
  fun piped_values(note)  (handlers, may suspend)  captures []
    fun select()  (handlers, may suspend)  captures [note]
      chosen = note("first")  (handlers, resume [])
      return fn(input, extra)  (handlers, may suspend)  captures [chosen]
        %1 = Pair.Pair(input, extra)  (immediate)
        return Pair.Pair(chosen, %1)  (immediate)
    %2 = select()  (handlers, resume [note])
    %3 = note("input")  (handlers, resume [note, %2])
    %4 = note("extra")  (handlers, resume [%2, %3])
    return %2(%3, %4)  (handlers, forward)
  $ example sample
  fun sample(n, observe)  (handlers, may suspend)  captures []
    fun inc(x)  (immediate)  captures []
      return x + 1 [Numeric Int]
    %1 = inc(n)  (immediate)
    %2 = observe(n)  (handlers, resume [%1])
    return Pair.Pair(%1, %2)  (immediate)

A condition must resume to check its answer. The next assertion is the
only use of ready; the result still needs x.

  $ cat > example.nite <<'EOF'
  > fun keep(test, ready, x) = let assert test() assert ready in x
  > main = keep(fn () -> True, True, 42)
  > EOF
  $ ./calls.exe --ordered example.nite keep
  fun keep(test, ready, x)  (handlers, may suspend)  captures []
    %1 = test()  (handlers, resume [ready, x])
    assert %1
    assert ready
    return x

Each failure answers just its own block. The inner step still needs x from
outside, and the last note needs the first argument, not x or inner.

  $ example nested_argument
  fun nested_argument(step, note)  (handlers, may suspend)  captures []
    %9 = block : Result.Result<Pair.Pair<Result.Result<Bool, t1>, Int>, t1>
      %1 = step(1)  (handlers, resume [step, note])
      Result.Ok(x) <- %1  (else give failure)
      inner = block : Result.Result<Bool, t1>
        %2 = step(2)  (handlers, resume [note, x])
        Result.Ok(y) <- %2  (else give failure)
        %3 = y + 1 [Numeric Int]
        %4 = note(%3)  (handlers, resume [note, x])
        %5 = %4 == 3
        give Result.Ok(%5)  (immediate)
      %6 = x + 3 [Numeric Int]
      %7 = note(%6)  (handlers, resume [note, inner])
      %8 = Pair.Pair(inner, %7)  (immediate)
      give Result.Ok(%8)  (immediate)
    %10 = note(5)  (handlers, resume [%9])
    return Pair.Pair(%9, %10)  (immediate)

Both calls in the inner block need y from outside the outer block.

  $ example nested_choices
  fun nested_choices(note, x, y)  (handlers, may suspend)  captures []
    %6 = block : Pair.Pair<Int, Int>
      %1 = note(0)  (handlers, resume [note, x, y])
      %2 = %1 == 0
      if %2
        %5 = block : Int
          %3 = note(1)  (handlers, resume [note, x, y])
          %4 = %3 == 1
          if %4
            give note(2)  (handlers, resume [x, y])
          else
            give 0
        give Pair.Pair(%5, x)  (immediate)
      else
        give Pair.Pair(0, 0)  (immediate)
    return Pair.Pair(%6, y)  (immediate)

In count the second wait still needs note for the next turn. In parked the
recursive call needs no locals, but must resume at the addition.

  $ example loop
  fun loop(note)  (handlers, may suspend)  captures []
    fun count(n, total)  (handlers, may suspend)  captures [note]
      %1 = n == 0
      if %1
        return total
      else
        %2 = n - 1 [Numeric Int]
        %3 = note(%2)  (handlers, resume [note, n, total])
        %4 = note(n)  (handlers, resume [note, total, %3])
        %5 = total + %4 [Numeric Int]
        recur count(%3, %5)
    return count(3, 0)  (handlers, forward)
  $ ./calls.exe --ordered ../cli.t/tasks/long.nite parked
  fun parked(n)  (handlers, may suspend)  captures []
    %1 = n == 0
    if %1
      return 0
    else
      %2 = Task.yield()  (handlers, resume [n])
      Unit.Unit = %2
      %3 = n - 1 [Numeric Int]
      %4 = parked(%3)  (handlers, resume [])
      return 1 + %4 [Numeric Int]

Before installation the seed still needs respond. During job the frame
holds it. The answer takes n from the frame, not from the definition site,
and even its final call has to come back to commit the state.

  $ cat > example.nite <<'EOF'
  > effect Get = fun get() : Int end
  > fun installed(seed, job, respond, suffix) =
  >   Pair(handle job(get) with n = seed() | get() -> respond(n) end, suffix)
  > fun tailed(job, n) = handle job(get) with | get() -> n end
  > fun stateful(job) = handle job(get) with n = 0 | get() -> Pair(n, n + 1) end
  > fun carried(step, done) =
  >   let fun count(n) = if n == 0 then done(count) else count(step(n))
  >   in count(3)
  > main = 0
  > EOF
  $ ./calls.exe --ordered example.nite installed
  fun installed(seed, job, respond, suffix)  (handlers, may suspend)  captures []
    %1 = seed()  (handlers, resume [job, respond, suffix])
    %2 = handle with n = %1
      give job(get)  (handlers, resume [suffix])
    | get()  (handlers, may suspend)  captures [respond]
      return respond(n)  (handlers, resume [])
    return Pair.Pair(%2, suffix)  (immediate)

The stateless handler can forward the final wait. With state there's still
work to do: pair the target's answer with the final state.

  $ ./calls.exe --ordered example.nite tailed
  fun tailed(job, n)  (handlers, may suspend)  captures []
    return handle
      give job(get)  (handlers, forward)
    | get()  (handlers, may suspend)  captures [n]
      return n
  $ ./calls.exe --ordered example.nite stateful
  fun stateful(job)  (handlers, may suspend)  captures []
    return handle with n = 0
      give job(get)  (handlers, resume [])
    | get()  (handlers, may suspend)  captures []
      %1 = n + 1 [Numeric Int]
      return Pair.Pair(n, %1)  (immediate)

The transfer itself does not read count, but the next turn can pass count
as a value. Keep it across step without making it capture itself.

  $ ./calls.exe --ordered example.nite carried
  fun carried [#1, #2](step, done)  (handlers, may suspend)  captures []
    fun count(n)  (handlers, may suspend)  captures [step, done, #1, #2]
      %1 = n == 0 via #1 [#2]
      if %1
        return done(count)  (handlers, forward)
      else
        %2 = step(n)  (handlers, resume [step, done, count, #1, #2])
        recur count(%2)
    return count(3 via #1)  (handlers, forward)
