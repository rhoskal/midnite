The original client doesn't select or import Stack. It passes the parser's
result straight to Queue.Batch. Queue uses the same stack privately.

  $ midnite fmt --check parser queue-batch jobs
  $ midnite lint parser queue-batch jobs
  $ midnite package check parser
  Checked community/parser: Parser
  $ midnite package check queue-batch
  Checked garden/queue-batch: Queue.Batch
  $ midnite package check jobs
  Checked shop/jobs: Main
  $ midnite check parser/src/Parser.nite
  fun batch(text : String, read : (String) uses e -> Option<a>) uses e : Option<Stack.Stack<a>>
  $ midnite check queue-batch/src/Queue/Batch.nite
  fun enqueue(queue : Queue.Queue<a>, batch : Stack.Stack<a>) : Queue.Queue<a>
  $ midnite run jobs/src/Main.nite
  Some([1, 2, 3])
  $ midnite test jobs --verbose
  PASS  JobsTest  2 tests
  2 tests passed
  $ midnite build jobs/src/Main.nite -o out/jobs.mjs
  Compiled jobs/src/Main.nite to out/jobs.mjs
  $ find out/midnite-packages -type f | LC_ALL=C sort
  out/midnite-packages/local/community/parser/Parser.mjs
  out/midnite-packages/local/garden/queue-batch/Queue/Batch.mjs
  out/midnite-packages/local/garden/queue/Queue.mjs
  out/midnite-packages/local/garden/stack/Stack.mjs

Try a breaking release of Stack with a named argument. Only Parser has
adapted. Parser's own declarations haven't changed. The diff should flag
Stack.push for review, not claim Parser broke its own signature. Forcing
the whole graph onto the new Stack breaks Queue.

  $ mkdir -p trial/packages
  $ cat > trial/midnite.toml <<'EOF'
  > [workspace]
  > "garden/stack" = "packages/stack"
  > "garden/stack-old" = "packages/old"
  > "garden/queue" = "packages/queue"
  > "garden/queue-batch" = "packages/queue-batch"
  > "community/parser" = "packages/parser"
  > "shop/jobs" = "packages/jobs"
  > EOF
  $ cp -R stack queue queue-batch parser jobs trial/packages/
  $ change() {
  >   awk "$2" "$1" > changed && mv -f changed "trial/packages/$1"
  > }
  $ change stack/src/Stack.nite '{ sub(/push\(stack, value\)/, "push(stack, ~value)"); print }'
  $ change parser/src/Parser.nite '{ sub(/push\(values, value\)/, "push(values, ~value)"); print }'
  $ midnite package diff stack trial/packages/stack
  garden/stack: major change
    breaking: `Stack.push` changed named arguments (none → 2: `~value`)
  $ midnite package diff parser trial/packages/parser
  community/parser: review required
    review: shared dependency: `garden/stack:Stack.push` changed named arguments (none → 2: `~value`)
  $ midnite check trial/packages/jobs/src/Main.nite
  $TESTCASE_ROOT/trial/packages/queue/src/Queue.nite:24:50: error: the argument `value` of `Stack.push` is passed by name
  
   24 |     Queue(..queue, back = Stack.push(queue.back, value))
      |                                                  ^^^^^
  
  hint: write `~value`
  
  midnite: could not compile trial/packages/jobs/src/Main.nite
  [123]

The local workspace has one slot per scoped name. Model two slots by giving
just the old definition a separate identity. Queue never hands out a Stack,
so the unchanged client still runs if only Queue gets the old one.

  $ cp -R stack trial/packages/old
  $ older='{ sub(/garden\/stack/, "garden/stack-old"); print }'
  $ awk "$older" stack/midnite.toml > changed && mv -f changed trial/packages/old/midnite.toml
  $ change queue/midnite.toml "$older"
  $ midnite run trial/packages/jobs/src/Main.nite
  Some([1, 2, 3])

Queue.Batch can use either version of to_list. But now try also giving it
the old one. Both libraries still check. Neither constructor has changed,
yet the stack the client hands across their boundary is the wrong type.

  $ change queue-batch/midnite.toml "$older"
  $ midnite package check trial/packages/parser
  Checked community/parser: Parser
  $ midnite package check trial/packages/queue-batch
  Checked garden/queue-batch: Queue.Batch
  $ midnite check trial/packages/jobs/src/Main.nite
  trial/packages/jobs/src/Main.nite:15:33: error: argument 2 of `Batch.enqueue` must be a garden/stack-old:Stack.Stack<a>, but this is a garden/stack:Stack.Stack<Int>
  
   15 |     Some(Batch.enqueue(pending, jobs))
      |                                 ^^^^
  
  hint: `garden/stack-old` and `garden/stack` each define their own `Stack.Stack`; use the same package on both sides or convert between the types
  
  midnite: could not compile trial/packages/jobs/src/Main.nite
  [123]
