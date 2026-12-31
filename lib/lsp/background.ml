type t = {
  workers : Eio.Executor_pool.t;
  mutable revision : int;
  mutable checked : int;  (** the revision of the last sweep that ended *)
  progress : Eio.Condition.t;
}

(* One domain: the checks run one after another, and nothing else runs the
   compiler, so its state is never shared. *)
let create ~sw domains =
  {
    workers = Eio.Executor_pool.create ~sw ~domain_count:1 domains;
    revision = 0;
    checked = 0;
    progress = Eio.Condition.create ();
  }

let changed t =
  t.revision <- t.revision + 1;
  Eio.Condition.broadcast t.progress

let revision t = t.revision
let on_worker t f = Eio.Executor_pool.submit_exn t.workers ~weight:1.0 f
let progressed t = Eio.Condition.broadcast t.progress
let is_stale t = t.checked < t.revision

let await t ready =
  while not (ready ()) do
    Eio.Condition.await_no_mutex t.progress
  done

let rec check_when_stale t sweep =
  await t (fun () -> is_stale t);
  let revision = t.revision in
  sweep ~revision;
  if t.revision = revision then begin
    t.checked <- revision;
    progressed t
  end;
  check_when_stale t sweep

let await_settled t = await t (fun () -> not (is_stale t))
