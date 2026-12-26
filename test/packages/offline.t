The driver uses typed version intervals, not new midnite.toml syntax.
Selecting a compatible graph is explicit. The index knows about Parser 1.1
and Stack 2.0, but the latest parser would need a different Stack from Queue.

  $ ./offline.exe public select > jobs.lock
  catalogue public:community/parser
  catalogue public:garden/queue
  catalogue public:garden/queue-batch
  catalogue public:garden/stack
  $ ./offline.exe public select --new-parser
  catalogue public:community/parser
  catalogue public:garden/queue
  cannot share one release of public:garden/stack in this selection:
    company:shop/jobs -> public:community/parser@1.1.0 requires >=2.0.0 and <3.0.0
    company:shop/jobs -> public:garden/queue@1.0.0 requires >=1.2.0 and <2.0.0
  [1]

A separate process gets only the lock on stdin. Recheck the graph and the
original client with exactly the verified bytes. No catalogue requests.

  $ ./offline.exe public replay < jobs.lock
  cache public:community/parser@1.0.0
  cache public:garden/queue@1.0.0
  cache public:garden/queue-batch@1.0.0
  cache public:garden/stack@1.2.0
  Checked shop/jobs: Main

The same sources also work with only company metadata and no public probes.
Even identical contents at both authorities don't make the locks interchangeable.

  $ ./offline.exe company select > internal.lock
  catalogue company:community/parser
  catalogue company:garden/queue
  catalogue company:garden/queue-batch
  catalogue company:garden/stack
  $ ./offline.exe company replay < internal.lock
  cache company:community/parser@1.0.0
  cache company:garden/queue@1.0.0
  cache company:garden/queue-batch@1.0.0
  cache company:garden/stack@1.2.0
  Checked shop/jobs: Main
  $ ./offline.exe company replay < jobs.lock
  the lock does not match this project's requirements
  [1]

Replace 1.2.0 on disk with the named-argument release from versions.t. A
cache miss or a mismatch isn't a reason to look for a different release.

  $ mv stack/src/Stack.nite saved
  $ ./offline.exe public replay < jobs.lock
  cache public:community/parser@1.0.0
  cache public:garden/queue@1.0.0
  cache public:garden/queue-batch@1.0.0
  cache public:garden/stack@1.2.0
  missing offline input: public:garden/stack@1.2.0
  [1]
  $ awk '{ sub(/push\(stack, value\)/, "push(stack, ~value)"); print }' saved > stack/src/Stack.nite
  $ ./offline.exe public replay < jobs.lock
  cache public:community/parser@1.0.0
  cache public:garden/queue@1.0.0
  cache public:garden/queue-batch@1.0.0
  cache public:garden/stack@1.2.0
  wrong contents for public:garden/stack@1.2.0
  [1]

Even a matching digest in the lock and cache cannot authorise replacing a
release. Use the actual digest of 2.0.0 for the 1.2.0 pin. Reject the lock
before opening the cache, not at the first compile error in Queue.

  $ awk '{ sub(/f7b0a005[a-f0-9]+/, "9b3755d17b0a74cc700d30bb9075aa9edbcbc59e6c4a9fc9f38489acaef8c12c"); print }' jobs.lock > forged.lock
  $ ./offline.exe public replay < forged.lock
  unapproved release: public:garden/stack@1.2.0
  [1]

The version trial can't silently omit an edge in the client's manifest,
even if another package has already brought Stack into the graph.

  $ mv jobs/midnite.toml previous
  $ awk '{print} END {print "[test-dependencies]\n\"midnite/check\" = { modules = [\"Support.Table\"] }"}' previous > jobs/midnite.toml
  $ ./offline.exe public select
  manifest does not match release inputs for company:shop/jobs
  [1]
  $ awk '{print} END {print "\"garden/stack\" = { modules = [\"Stack\"] }"}' previous > jobs/midnite.toml
  $ ./offline.exe public replay < jobs.lock
  manifest does not match release inputs for company:shop/jobs
  [1]
