// The unit of admission is an exchange, not a socket. One worker owns
// the exchange until BOTH its Midnite cleanup and transport release finish.
// The transport offers only complete requests. It owns everything else,
// including an in-progress bind, partial reads and rejected requests.
export function serving(drainMs) {
  const idle = new Set();
  let active = 0, sealed = false, transport, stopped, timer, deadline;

  function offer(request, exchange) {
    if (sealed || !idle.size) return false;
    const handoff = idle.values().next().value;
    idle.delete(handoff);
    active++;
    handoff(request, exchange);
    return true;
  }

  function seal() {
    sealed = true;
    for (const handoff of idle) handoff();
    idle.clear();
  }

  function finish() {
    clearTimeout(timer);
    const done = stopped;
    stopped = undefined;
    done();
  }

  function abort() {
    stopped = undefined;
    seal();
    clearTimeout(timer);
    transport?.stop(true);
    return true; // Withdraw the wait without a result. Close still joins.
  }

  function fail(reason) {
    if (!stopped) return;
    const done = stopped;
    abort();
    done(reason);
  }

  // A busy application can keep the timer callback off the event loop.
  // Check elapsed time on dispatch, reply and last release as well.
  function expired() {
    if (deadline === undefined || performance.now() < deadline) return false;
    fail("DrainTimedOut");
    return true;
  }

  function drain() {
    if (sealed) return;
    seal();
    transport.stop(false);
    if (!active) return finish();
    deadline = performance.now() + drainMs;
    function check() {
      if (!expired()) timer = setTimeout(check, Math.ceil(deadline - performance.now()));
    }
    check();
  }

  function slot() {
    let current;
    const live = () => stopped !== undefined && !expired() && current.active();
    return {
      next(done) {
        if (sealed) return done();
        function handoff(request, exchange) {
          // Register ownership before waking the worker. If cancelled in
          // the ready queue its already installed finalizer releases it.
          current = exchange;
          done(request);
        }
        idle.add(handoff);
        return () => idle.delete(handoff);
      },
      active: live,
      abandoned: wake => current.abandoned(wake),
      send(response) {
        if (live()) current.send(response);
      },
      release(done) {
        if (!current) return done();
        const exchange = current;
        current = undefined;
        exchange.release(() => {
          active--;
          if (!active && sealed && stopped && !expired()) finish();
          done();
        });
      },
    };
  }

  return {
    slot, drain, abort,
    start(bind, done) {
      stopped = done;
      transport = bind(offer, fail);
      return abort;
    },
    close(done) {
      if (!sealed) abort();
      if (transport) transport.closed(done);
      else done();
    },
  };
}
