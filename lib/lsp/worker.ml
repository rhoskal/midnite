type t = {
  lock : Mutex.t;
  reader : Unix.file_descr;
  writer : Unix.file_descr;
  mutable signalled : bool;
  mutable stopped : bool;
  mutable checks : Checks.t;
}

(* The pipe is an interruptible timer wakeup, not a work queue. At most one
   byte is outstanding, even if a burst of edits arrives during a long check. *)
let signal t =
  if not t.signalled then begin
    ignore (Unix.write_substring t.writer "!" 0 1);
    t.signalled <- true
  end

let update t change =
  Mutex.protect t.lock (fun () ->
      let checks = change t.checks in
      if checks != t.checks then begin
        t.checks <- checks;
        signal t
      end)

let document t ~documents event = update t (Checks.document ~documents event)
let watched t ~documents events = update t (Checks.watched ~documents events)

let cancel t =
  Mutex.protect t.lock (fun () ->
      t.stopped <- true;
      signal t)

let work t ~library ~files ~client ~publish =
  let interrupted timeout =
    try
      let ready, _, _ = Unix.select [ t.reader ] [] [] timeout in
      ready <> []
    with Unix.Unix_error (EINTR, _, _) -> true
  in
  let next () =
    Mutex.protect t.lock (fun () ->
        if t.signalled then begin
          ignore (Unix.read t.reader (Bytes.create 1) 0 1);
          t.signalled <- false
        end;
        if t.stopped then None else Some (Checks.next t.checks))
  in
  let check job =
    let cancelled () =
      Mutex.protect t.lock (fun () ->
          t.stopped || not (Checks.current t.checks job))
    in
    match Checks.run ~library ~files ~client ~cancelled job with
    | None -> ()
    | Some result ->
        (* Accept and publish under the same lock as input changes. The
           compiler itself never holds this lock. *)
        Mutex.protect t.lock (fun () ->
            if not t.stopped then begin
              let checks, messages = Checks.finish ~client t.checks result in
              t.checks <- checks;
              List.iter publish messages
            end)
  in
  let rec loop () =
    match next () with
    | None -> ()
    | Some plan ->
        (match plan with
        | Idle -> ignore (interrupted (-1.))
        | Debounce job -> if not (interrupted 0.120) then check job
        | Ready job -> check job);
        loop ()
  in
  loop ()

let with_worker ?sources ~library ~files ~client ~publish run =
  let reader, writer = Unix.pipe ~cloexec:true () in
  Fun.protect ~finally:(fun () ->
      Unix.close reader;
      Unix.close writer)
  @@ fun () ->
  let t =
    {
      lock = Mutex.create ();
      reader;
      writer;
      signalled = false;
      stopped = false;
      checks = Checks.create ?sources ();
    }
  in
  let domain =
    Domain.spawn (fun () -> work t ~library ~files ~client ~publish)
  in
  Fun.protect
    ~finally:(fun () ->
      cancel t;
      Domain.join domain)
    (fun () -> run t)
