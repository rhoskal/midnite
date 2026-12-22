type 'a query = {
  id : Jsonrpc.Id.t;
  path : string;
  offset : int;
  reply : [ `Cancelled | `Resolved of 'a option ] -> unit;
}

type task =
  | Assist of Analysis.Assist.t query
  | Refactor : {
      request : 'a query;
      warning : Lsp.Types.Range.t option;
      run : Analysis.Refactor.t -> 'a option;
    }
      -> task

let task_id = function
  | Assist q -> q.id
  | Refactor { request; _ } -> request.id

let dismiss reason task =
  let send q =
    match reason with
    | `Cancelled -> q.reply `Cancelled
    | `Superseded -> q.reply (`Resolved None)
  in
  match task with Assist q -> send q | Refactor { request; _ } -> send request

type t = {
  lock : Mutex.t;
  reader : Unix.file_descr;
  writer : Unix.file_descr;
  mutable signalled : bool;
  mutable stopped : bool;
  mutable checks : Checks.t;
  mutable waiting : Checks.resolution query list;
  mutable tasks : task list;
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

(* Cursor recovery and refactoring need their own analysis. Run them on the
   same checker, ahead of the typing pause. Only tasks for the current inputs
   can still be in this queue. *)
let enqueue t documents task =
  let unsaved = Documents.unsaved documents in
  Mutex.protect t.lock (fun () ->
      t.unsaved <- unsaved;
      t.tasks <- task :: t.tasks;
      signal t)

let assist t ~documents ~id ~path ~offset reply =
  enqueue t documents (Assist { id; path; offset; reply })

let refactor ?warning t ~documents ~id ~path ~offset ~run reply =
  enqueue t documents
    (Refactor { request = { id; path; offset; reply }; warning; run })

let keep_tasks t tasks =
  t.tasks <- tasks;
  if tasks = [] then t.unsaved <- []

let cancel_query t id =
  let keep get_id cancel queries =
    let cancelled, waiting =
      List.partition (fun q -> Jsonrpc.Id.equal (get_id q) id) queries
    in
    List.iter cancel cancelled;
    waiting
  in
  Mutex.protect t.lock (fun () ->
      t.waiting <- keep (fun q -> q.id) (fun q -> q.reply `Cancelled) t.waiting;
      keep_tasks t (keep task_id (dismiss `Cancelled) t.tasks))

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
        List.iter (dismiss `Superseded) (List.rev t.tasks);
        keep_tasks t []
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
      let tasks = List.rev t.tasks in
      keep_tasks t [];
      (take_waiting t, tasks))

let cancel t =
  let waiting, tasks = stop t in
  List.iter (fun h -> h.reply `Cancelled) waiting;
  List.iter (dismiss `Cancelled) tasks

let work t ~sources ~library ~files ~project ~client ~publish =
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
          match List.rev t.tasks with
          | task :: _ -> Some (`Task (task, t.unsaved))
          | [] -> Some (`Check (Checks.next t.checks)))
  in
  let inspect task unsaved =
    (* Membership by identity rejects stale work, even after ID reuse. *)
    let accept answer =
      Mutex.protect t.lock (fun () -> if List.memq task t.tasks then answer ())
    in
    match task with
    | Assist request ->
        let result =
          Analysis.assist ~sources ~library ~files ~unsaved ~path:request.path
            ~offset:request.offset
        in
        accept (fun () ->
            (* Share simultaneous completion and signature help requests. *)
            let keep = function
              | Assist r when r.path = request.path && r.offset = request.offset
                ->
                  r.reply (`Resolved result);
                  false
              | _ -> true
            in
            keep_tasks t (List.rev (List.filter keep (List.rev t.tasks))))
    | Refactor { request; warning; run } ->
        (* Editors can request a code action at each cursor movement. *)
        let needed range =
          Mutex.protect t.lock (fun () ->
              Checks.may_fix t.checks ~path:request.path ~range)
        in
        let cancelled () =
          Mutex.protect t.lock (fun () -> not (List.memq task t.tasks))
        in
        let result =
          if Option.fold ~none:true ~some:needed warning then
            Analysis.refactor ~sources ~library ~files ~unsaved ~project
              ~cancelled ~path:request.path run
          else None
        in
        accept (fun () ->
            keep_tasks t (List.filter (fun q -> q != task) t.tasks);
            request.reply (`Resolved result))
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
    | Some (`Task (task, unsaved)) ->
        inspect task unsaved;
        loop ()
    | Some (`Check plan) ->
        (match plan with
        | Idle -> ignore (interrupted (-1.))
        | Debounce job -> if not (interrupted 0.120) then check job
        | Ready job -> check job);
        loop ()
  in
  loop ()

let with_worker ?sources ~library ~files ~project ~client ~publish ~on_failure
    run =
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
      tasks = [];
      unsaved = [];
    }
  in
  let domain =
    Domain.spawn (fun () ->
        try work t ~sources ~library ~files ~project ~client ~publish
        with exn -> on_failure exn)
  in
  Fun.protect
    ~finally:(fun () ->
      (* After EOF or a transport error there is nobody left to answer. *)
      ignore (stop t);
      Domain.join domain)
    (fun () -> run t)
