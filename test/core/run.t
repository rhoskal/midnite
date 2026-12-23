The first use of apply needs no groups. Its implementation still has to
accept callbacks that need the caller's handlers.

  $ cat > example.nite <<'EOF'
  > fun both(step) =
  >   let
  >     fun inc(n) = n + 1
  >     fun apply(f) = f(1) |> inc()
  >   in Pair(apply(inc), apply(step))
  > main = 0
  > EOF
  $ ./calls.exe example.nite both
  fun both : ((Int) uses e -> Int) uses e -> Pair.Pair<Int, Int>
    fun inc : (Int) -> Int
    fun apply : ((Int) uses e -> Int) uses e -> Int
      4:20  value f@4:15 : (Int) uses e -> Int  (handlers, may suspend)
      4:28  fun inc@3:9 : (Int) -> Int  (immediate)
    5:11  fun apply@4:9 : ((Int) -> Int) -> Int  (handlers, may suspend)
    5:23  fun apply@4:9 : ((Int) uses e -> Int) uses e -> Int  (handlers, may suspend)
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

A loop turn can change the types it passes and swap the evidence.

  $ cat > example.nite <<'EOF'
  > fun swap(x : a, y : b, n : Int) : Bool where a : Comparable, b : Comparable =
  >   if n == 0 then x <= x and y <= y else y |> swap(x, n - 1)
  > main = True
  > EOF
  $ ./calls.exe example.nite swap
  fun swap [#1, #2] : (t1, t2, Int) -> Bool
    2:46  recur swap@1:5 [#2, #1] : (t2, t1, Int) -> Bool  (immediate)
