Batches compares parsed job lists without naming Stack. The alternative
Stack builds its list on demand. The same Parser source checks with either.

  $ midnite fmt --check batches stack-lazy
  $ midnite lint batches stack-lazy
  $ mkdir -p old/packages
  $ cp ../midnite.toml old/
  $ cp -R batches jobs parser queue queue-batch stack old/packages/
  $ cp -R old current
  $ cp stack-lazy/src/Stack.nite current/packages/stack/src/
  $ midnite package check old/packages/batches
  Checked shop/batches: Batches
  $ midnite test old/packages/batches --verbose
  2 documentation examples passed
  $ midnite run old/packages/jobs/src/Main.nite
  Some([1, 2, 3])
  $ midnite run current/packages/jobs/src/Main.nite
  Some([1, 2, 3])
  $ midnite package diff old/packages/parser current/packages/parser
  community/parser: major change
    breaking: `garden/stack:Stack.Stack` lost `Eq`; clients can no longer use `==`
  $ midnite package check current/packages/batches 2> error
  [123]
  $ grep 'error:' error
  $TESTCASE_ROOT/current/packages/batches/src/Batches.nite:15:5: error: `==` can't compare values of type `Option<garden/stack:Stack.Stack<Int>>`

Rebuild the old release against today's dependencies instead and the
comparison misses the break. test_acceptance.ml exercises the stored graphs.

  $ cp stack-lazy/src/Stack.nite old/packages/stack/src/
  $ midnite package diff old/packages/parser current/packages/parser
  community/parser: no checked API changes (patch candidate)
