The baseline and the current package have the same scoped name, but are
separate checkouts. The current queue uses an external stack. The other
queue appends to a single list. Neither exposes its representation.

  $ midnite package check stack
  Checked garden/stack: Stack
  $ midnite package check queue-list
  Checked garden/queue: Queue
  $ midnite package check queue
  Checked garden/queue: Queue
  $ midnite test stack --verbose
  PASS  StackTest  3 tests
  3 tests passed
  $ midnite test queue --verbose
  PASS  QueueTest  2 tests
  2 tests passed
  $ midnite package diff stack queue
  midnite: cannot compare different packages: `garden/stack` and `garden/queue`
  [123]

Run the exact same client under both releases. Enqueuing 1 and 2 gives the
same queue as enqueuing 0, 1 and 2 and removing the 0. Structural equality
compares the stacks individually, so it can disagree with dequeue order.

  $ cp queue/test/history.nite queue-list/src/history.nite
  $ midnite run queue-list/src/history.nite
  Some(Comparison(items = [1, 2], logical = True, structural = True))
  $ midnite run queue/test/history.nite
  Some(Comparison(items = [1, 2], logical = True, structural = False))
  $ midnite docs queue-list/src/Queue.nite --format markdown -o old-docs
  Documented queue-list/src/Queue.nite in old-docs
  $ midnite docs queue/src/Queue.nite --format markdown -o new-docs
  Documented queue/src/Queue.nite in new-docs
  $ diff -r old-docs new-docs
  $ midnite package diff queue-list queue
  garden/queue: review required
    review: `Queue.Queue` still supports `==`, but its representation changed; compare values built in different ways
  $ midnite package diff queue queue
  garden/queue: no checked API changes (patch candidate)
