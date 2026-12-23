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

A loop turn can change the types it passes and swap the evidence.

  $ cat > example.nite <<'EOF'
  > fun swap(x : a, y : b, n : Int) : Bool where a : Comparable, b : Comparable =
  >   if n == 0 then x <= x and y <= y else y |> swap(x, n - 1)
  > main = True
  > EOF
  $ ./calls.exe example.nite swap
  fun swap [#1, #2] : (t1, t2, Int) -> Bool
    2:46  recur swap@1:5 [#2, #1] : (t2, t1, Int) -> Bool  (immediate)
