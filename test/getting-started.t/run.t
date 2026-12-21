Take the edits and expected output from the guide. Only run commands written
here, not shell code from Markdown.

  $ awk '
  >   BEGIN { split("greeting tests shorter more_tests trimmed main", steps) }
  >   /^```+midnite$/ { out = steps[++n]; next }
  >   /^```console$/ { out = "expected"; next }
  >   /^```text$/ { out = "values"; next }
  >   /^```+$/ { out = ""; next }
  >   out { print > out }
  > ' ../../docs/getting-started.md
  $ log=$PWD/session
  $ demo() { printf '$ %s\n' "$1" >>"$log"; sh -c "$1" >>"$log" 2>&1; }
  $ demo 'midnite init hello'
  $ cd hello
  $ echo '$ cd hello' >>"$log"
  $ diff -u ../main src/Main.nite
  $ diff -u ../greeting src/Greeting.nite
  $ diff -u ../tests test/GreetingTest.nite
  $ midnite fmt --check
  $ demo 'midnite run src/Main.nite -- Alice'
  $ demo 'midnite run src/Main.nite'
  $ demo 'midnite check src/Greeting.nite'
  $ demo 'midnite test'

Keep the documentation when shortening the function. Alice still gets a
working greeting, and only the named test fails.

  $ awk '/^fun hello/ {exit} {print}' ../greeting > src/Greeting.nite
  $ cat ../shorter >> src/Greeting.nite
  $ midnite fmt --check
  $ demo 'midnite run src/Main.nite -- Alice'
  $ demo 'midnite test'
  [1]
  $ cp ../greeting src/Greeting.nite
  $ demo "midnite test --exact GreetingTest.empty_name 'test/GreetingTest.nite'"
  $ demo 'midnite test'

Make the new test fail before changing the implementation and the examples.

  $ demo "midnite run src/Main.nite -- '  Sam Lee  '"
  $ cp ../more_tests test/GreetingTest.nite
  $ midnite test >failure 2>&1
  [1]
  $ grep '^FAIL' failure
  FAIL  GreetingTest.pasted_name
  $ grep -E '^(expected|actual):' failure >values
  $ diff -u ../values values
  $ cp ../trimmed src/Greeting.nite
  $ midnite fmt --check
  $ demo 'midnite test'
  $ demo "midnite run src/Main.nite -- '  Sam Lee  '"
  $ demo 'midnite check src/Main.nite'
  $ diff -u ../expected "$log"
  $ midnite docs src/Greeting.nite -o reference
  Documented src/Greeting.nite in reference
  $ test -f reference/Greeting.html
