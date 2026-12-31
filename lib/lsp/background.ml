type t = {
  workers : Eio.Executor_pool.t;
  mutable revision : int;
  mutable checked : int;  (** the revision of the last round that ended *)
  changes : Eio.Condition.t;
  rounds : Eio.Condition.t;
}

(* One domain: the checks run one after another, and nothing else runs the
   compiler, so its state is never shared. *)
let create ~sw domains =
  {
    workers = Eio.Executor_pool.create ~sw ~domain_count:1 domains;
    revision = 0;
    checked = 0;
    changes = Eio.Condition.create ();
    rounds = Eio.Condition.create ();
  }

let changed t =
  t.revision <- t.revision + 1;
  Eio.Condition.broadcast t.changes

let revision t = t.revision
let on_worker t f = Eio.Executor_pool.submit_exn t.workers ~weight:1.0 f
let is_stale t = t.checked < t.revision

let rec check_when_stale t round =
  while not (is_stale t) do
    Eio.Condition.await_no_mutex t.changes
  done;
  let revision = t.revision in
  round ~revision;
  if t.revision = revision then begin
    t.checked <- revision;
    Eio.Condition.broadcast t.rounds
  end;
  check_when_stale t round

let await_settled t =
  while is_stale t do
    Eio.Condition.await_no_mutex t.rounds
  done
