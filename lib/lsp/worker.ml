type 'a query = {
  id : Jsonrpc.Id.t;
  path : string;
  offset : int;
  reply : [ `Cancelled | `Resolved of 'a option ] -> unit;
}

type t = {
  lock : Mutex.t;
  reader : Unix.file_descr;
  writer : Unix.file_descr;
  mutable signalled : bool;
  mutable stopped : bool;
  mutable checks : Checks.t;
  mutable waiting : Checks.resolution query list;
  mutable assists : Analysis.Assist.t query list;
  mutable unsaved : (string * string) list;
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

(* An unfinished name may need syntax recovery at exactly this position.
   Run these queries on the same checker, ahead of the typing pause. Only
   requests for the current inputs can still be in this queue. *)
let assist t ~documents ~id ~path ~offset reply =
  let unsaved = Documents.unsaved documents in
  Mutex.protect t.lock (fun () ->
      t.unsaved <- unsaved;
      t.assists <- { id; path; offset; reply } :: t.assists;
      signal t)

let keep_assists t requests =
  t.assists <- requests;
  if requests = [] then t.unsaved <- []

let cancel_query t id =
  let keep queries =
    let cancelled, waiting =
      List.partition (fun h -> Jsonrpc.Id.equal h.id id) queries
    in
    List.iter (fun h -> h.reply `Cancelled) cancelled;
    waiting
  in
  Mutex.protect t.lock (fun () ->
      t.waiting <- keep t.waiting;
      keep_assists t (keep t.assists))

let take_waiting t =
  let waiting = t.waiting in
  t.waiting <- [];
  List.rev waiting

let update ?(disk = false) t change =
  Mutex.protect t.lock (fun () ->
      let checks = change t.checks in
      (* A cursor query may be reading an import that the ordinary check
         didn't reach, e.g. when the entry failed to parse. *)
      if disk || checks != t.checks then begin
        List.iter (fun h -> h.reply (`Resolved None)) (List.rev t.assists);
        keep_assists t []
      end;
      if checks != t.checks then begin
        t.checks <- checks;
        (* Never interpret an old position against a replacement job. *)
        List.iter (fun h -> h.reply (`Resolved None)) (take_waiting t);
        signal t
      end)

let document t ~documents event = update t (Checks.document ~documents event)

let watched t ~documents events =
  update ~disk:true t (Checks.watched ~documents events)

let stop t =
  Mutex.protect t.lock (fun () ->
      t.stopped <- true;
      signal t;
      let assists = List.rev t.assists in
      keep_assists t [];
      (take_waiting t, assists))

let cancel t =
  let waiting, assists = stop t in
  let cancel h = h.reply `Cancelled in
  List.iter cancel waiting;
  List.iter cancel assists

let work t ~sources ~library ~files ~client ~publish =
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
        if t.stopped then None
        else
          match List.rev t.assists with
          | request :: _ -> Some (`Assist (request, t.unsaved))
          | [] -> Some (`Check (Checks.next t.checks)))
  in
  let inspect request unsaved =
    let result =
      Analysis.assist ~sources ~library ~files ~unsaved ~path:request.path
        ~offset:request.offset
    in
    Mutex.protect t.lock (fun () ->
        (* Membership by identity rejects cancelled and superseded work, even
           after ID reuse. Completion and signature help can share this one
           inspection while both requests are outstanding. *)
        if List.memq request t.assists then begin
          let here, later =
            List.partition
              (fun r -> r.path = request.path && r.offset = request.offset)
              t.assists
          in
          keep_assists t later;
          List.iter (fun r -> r.reply (`Resolved result)) (List.rev here)
        end)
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
    | Some (`Assist (request, unsaved)) ->
        inspect request unsaved;
        loop ()
    | Some (`Check plan) ->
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
      assists = [];
      unsaved = [];
    }
  in
  let domain =
    Domain.spawn (fun () -> work t ~sources ~library ~files ~client ~publish)
  in
  Fun.protect
    ~finally:(fun () ->
      (* After EOF or a transport error there is nobody left to answer. *)
      ignore (stop t);
      Domain.join domain)
    (fun () -> run t)
