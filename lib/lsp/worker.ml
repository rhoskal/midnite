type query = {
  id : Jsonrpc.Id.t;
  path : string;
  offset : int;
  reply : [ `Cancelled | `Resolved of Checks.resolution option ] -> unit;
}

type t = {
  lock : Mutex.t;
  reader : Unix.file_descr;
  writer : Unix.file_descr;
  mutable signalled : bool;
  mutable stopped : bool;
  mutable checks : Checks.t;
  mutable waiting : query list;
}

(* The pipe is an interruptible timer wakeup, not a work queue. At most one
   byte is outstanding, even if a burst of edits arrives during a long check. *)
let signal t =
  if not t.signalled then begin
    ignore (Unix.write_substring t.writer "!" 0 1);
    t.signalled <- true
  end

(* A query can arrive immediately after didOpen or during the typing pause.
   Share the scheduled check without blocking the protocol loop. *)
let answer t request =
  match Checks.resolve t.checks ~path:request.path ~offset:request.offset with
  | `Pending -> t.waiting <- request :: t.waiting
  | `Resolved _ as result -> request.reply result

let query t ~id ~path ~offset reply =
  Mutex.protect t.lock (fun () -> answer t { id; path; offset; reply })

let cancel_query t id =
  Mutex.protect t.lock (fun () ->
      let cancelled, waiting =
        List.partition (fun h -> Jsonrpc.Id.equal h.id id) t.waiting
      in
      t.waiting <- waiting;
      List.iter (fun h -> h.reply `Cancelled) cancelled)

let take_waiting t =
  let waiting = t.waiting in
  t.waiting <- [];
  List.rev waiting

let update t change =
  Mutex.protect t.lock (fun () ->
      let checks = change t.checks in
      if checks != t.checks then begin
        t.checks <- checks;
        (* Never interpret an old position against a replacement job. *)
        List.iter (fun h -> h.reply (`Resolved None)) (take_waiting t);
        signal t
      end)

let document t ~documents event = update t (Checks.document ~documents event)
let watched t ~documents events = update t (Checks.watched ~documents events)

let stop t =
  Mutex.protect t.lock (fun () ->
      t.stopped <- true;
      signal t;
      take_waiting t)

let cancel t = List.iter (fun h -> h.reply `Cancelled) (stop t)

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
            if (not t.stopped) && Checks.current t.checks job then begin
              let checks, messages = Checks.finish ~client t.checks result in
              t.checks <- checks;
              List.iter (answer t) (take_waiting t);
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
      waiting = [];
    }
  in
  let domain =
    Domain.spawn (fun () -> work t ~library ~files ~client ~publish)
  in
  Fun.protect
    ~finally:(fun () ->
      (* After EOF or a transport error there is nobody left to answer. *)
      ignore (stop t);
      Domain.join domain)
    (fun () -> run t)
