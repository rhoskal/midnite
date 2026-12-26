An unchanged application parses two replicas. The original policy takes the
first available result. The other requires equality. Neither policy knows
anything about the type returned by Parser.

  $ midnite fmt --check intake replicas replicas-agree
  $ midnite lint intake replicas replicas-agree
  $ midnite package diff replicas replicas-agree
  tools/replicas: review required
    review: `Replicas.choose` changed its constraints
  $ mkdir -p old/packages
  $ cp ../midnite.toml old/
  $ cp -R intake parser replicas stack old/packages/
  $ cp -R old lazy
  $ cp -R old agree
  $ cp stack-lazy/src/Stack.nite lazy/packages/stack/src/
  $ cp replicas-agree/src/Replicas.nite agree/packages/replicas/src/
  $ midnite run old/packages/intake/src/Intake.nite
  Pair(True, True)
  $ midnite run lazy/packages/intake/src/Intake.nite
  Pair(True, True)
  $ midnite run agree/packages/intake/src/Intake.nite
  Pair(True, False)
  $ midnite package diff old/packages/intake agree/packages/intake
  shop/intake: no checked API changes (patch candidate)

Either change works alone. Together the suppliers still check but their
client cannot pass a stack containing a function where equality is needed.

  $ cp -R lazy both
  $ cp replicas-agree/src/Replicas.nite both/packages/replicas/src/
  $ midnite package check both/packages/parser
  Checked community/parser: Parser
  $ midnite package check both/packages/replicas
  Checked tools/replicas: Replicas
  $ midnite package check both/packages/intake 2> error
  [123]
  $ grep -E 'error:|hint:' error
  $TESTCASE_ROOT/both/packages/intake/src/Intake.nite:16:27: error: argument 1 of `Replicas.choose` must be an Option<a>, but this is an Option<garden/stack:Stack.Stack<Int>>
  hint: `a` needs `Eq`; `garden/stack:Stack.Stack` can hold a function, and functions don't support equality

The range survey checks both graphs below without finding a contract change.
Only running the unchanged client tests the promise about job order.

  $ cp -R jobs queue queue-batch old/packages/
  $ cp -R old reverse
  $ awk '!/List.reverse\(\)/' queue-batch/src/Queue/Batch.nite > reverse/packages/queue-batch/src/Queue/Batch.nite
  $ midnite package diff old/packages/queue-batch reverse/packages/queue-batch
  garden/queue-batch: no checked API changes (patch candidate)
  $ midnite run old/packages/jobs/src/Main.nite
  Some([1, 2, 3])
  $ midnite run reverse/packages/jobs/src/Main.nite
  Some([1, 3, 2])
