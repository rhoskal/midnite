The reservations project has a managed command, but its tests need neither
networking nor a special test host. The same application runs at the boundary.

  $ midnite check src/Reservations.nite | grep '^fun respond'
  fun respond(request : Http.Request) uses Seats : Http.Response
  $ midnite check src/Main.nite | grep '^main'
  main : Cli.Program<() uses Cli.Arguments, Server.Listen, Task.Concurrent -> Cli.Exit>
  $ midnite test --verbose
  PASS  CommandTest  3 tests
  PASS  ConcurrencyTest  5 tests
  PASS  ReservationsTest  8 tests
  16 tests passed
  $ midnite build src/Main.nite -o out/Main.mjs
  Compiled src/Main.nite to out/Main.mjs
  $ node out/Main.mjs

A grant doesn't change the type of a program or supply application effects.

  $ midnite run src/Main.nite
  Listening denied. Run with --allow-listen=127.0.0.1:8080
  [1]
  $ NO_COLOR=1 midnite run src/Main.nite --allow-listen=localhost:8080
  Usage: midnite run [--help] [OPTION]… FILE [ARG]…
  midnite: option '--allow-listen': expected an IPv4 address and port such as
           127.0.0.1:8080
  [124]
  $ cat >src/NoStore.nite <<'EOF'
  > import Cli
  > import Http.Server as Server
  > import Reservations
  > fun start() =
  >   match Server.serve(Server.local(~port = 0), Reservations.respond) with
  >   | Ok(Unit) -> Cli.Success
  >   | Err(e) -> Cli.Failure(Server.describe(e))
  >   end
  > main = Cli.program(start)
  > EOF
  $ midnite run src/NoStore.nite --allow-listen=127.0.0.1:0
  src/NoStore.nite:9:1: error: the action in `main` needs `Reservations.Seats`, which `midnite run` does not provide
  
   9 | main = Cli.program(start)
     | ^^^^
  
  hint: answer the operations of `Reservations.Seats` with a `handle` inside the action
  
  midnite: could not compile src/NoStore.nite
  [123]
  $ cat >bad.nite <<'EOF'
  > import Http
  > import Http.Server as S
  > main = S.serve(S.local(~port = 0), fn (_) -> Http.ok("ok"))
  > EOF
  $ midnite check bad.nite
  bad.nite:3:8: error: this needs `S.Listen`, but computing the top-level value `main` must be pure
  
   3 | main = S.serve(S.local(~port = 0), fn (_) -> Http.ok("ok"))
     |        ^^^^^^^
  
  hint: start the server inside the action of a `Cli.program`, not while defining a value
  
  midnite: could not compile bad.nite
  [123]
  $ cat >test/BadTest.nite <<'EOF'
  > module BadTest exposing (live)
  > import Http
  > import Http.Server as Web
  > import Test
  > fun live() = Test.equal(Web.serve(Web.local(~port = 0), fn (_) -> Http.ok("ok")), ~expected = Ok(Unit))
  > EOF
  $ midnite test test/BadTest.nite
  test/BadTest.nite:5:5: error: the test `live` needs `Web.Listen`
  
   5 | fun live() = Test.equal(Web.serve(Web.local(~port = 0), fn (_) -> Http.ok("ok")), ~expected = Ok(Unit))
     |     ^^^^
  
  hint: call the application with an `Http.request` in the test; only `midnite run` can start a listener
  
  midnite: could not compile test/BadTest.nite
  [123]

Check admission and lifetime separately from the host, then exercise the
real CLI, protocol and interruption paths on ephemeral loopback listeners.

  $ node slots.mjs
  $ midnite build test/Live.nite -o out/Live.mjs
  Compiled test/Live.nite to out/Live.mjs
  $ node --input-type=module < faults.mjs
  $ node requests.mjs
  $ node lifecycle.mjs
