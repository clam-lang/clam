module Set = Symbol.Set
module Points = Map.Make (Int)

type reach = Reachable | Unreachable
type fallthrough = Unmarked | Marked

type facts = {
  reach : reach;
  unset : Set.t;
  present : Set.t;
  fallthrough : fallthrough;
}

type point = int

(* A path that jumps is in [waiting] until the check gets to where it leads:

     goto t leave        waiting: leave has [a]
     goto t leave        waiting: leave has [either a b]
     arrive t leave      here is [either (either a b) here]

   As only the join is kept, a point costs the same for one `break` as for a
   thousand. *)
type t = {
  mutable here : facts;
  mutable waiting : facts Points.t;  (** what holds at each [goto], joined *)
  mutable next : point;
}

let nothing =
  {
    reach = Reachable;
    unset = Set.empty;
    present = Set.empty;
    fallthrough = Unmarked;
  }

let create () = { here = nothing; waiting = Points.empty; next = 0 }
let here t = t.here
let go_on t facts = t.here <- facts
let start t = go_on t nothing

let aside t f =
  let { here; waiting; next } = t in
  Fun.protect f ~finally:(fun () ->
      t.here <- here;
      t.waiting <- waiting;
      t.next <- next)

let stop t = go_on t { t.here with reach = Unreachable }

(* A branch that changes nothing leaves the set itself, however large it is. *)
let join sets a b = if a == b then a else sets a b

let either a b =
  match (a.reach, b.reach) with
  | Unreachable, _ -> b
  | Reachable, Unreachable -> a
  | Reachable, Reachable ->
      {
        reach = Reachable;
        unset = join Set.union a.unset b.unset;
        present = join Set.inter a.present b.present;
        fallthrough =
          (match (a.fallthrough, b.fallthrough) with
          | Marked, Marked -> Marked
          | Unmarked, _ | _, Unmarked -> Unmarked);
      }

let point t =
  let point = t.next in
  t.next <- point + 1;
  point

let from_gotos t point facts =
  Points.find_opt point t.waiting
  |> Option.fold ~none:facts ~some:(either facts)

let goto t point =
  t.waiting <- Points.add point (from_gotos t point t.here) t.waiting;
  stop t

let arrive t point = go_on t (from_gotos t point t.here)

let branch t (first_facts, check_first) (second_facts, check_second) =
  let joined = point t in
  go_on t first_facts;
  let first = check_first () in
  goto t joined;
  go_on t second_facts;
  let second = check_second () in
  arrive t joined;
  (first, second)

let is_reachable t =
  match t.here.reach with Reachable -> true | Unreachable -> false

let mark_fallthrough t = go_on t { t.here with fallthrough = Marked }
let enter_case t = go_on t { t.here with fallthrough = Unmarked }

let falls_through t : fallthrough option =
  if is_reachable t then Some t.here.fallthrough else None

let with_present symbol facts =
  { facts with present = Set.add symbol facts.present }

let declare t symbol =
  go_on t { t.here with unset = Set.add symbol t.here.unset }

let assign t symbol =
  go_on t
    {
      t.here with
      unset = Set.remove symbol t.here.unset;
      present = Set.remove symbol t.here.present;
    }

let is_unset t symbol = is_reachable t && Set.mem symbol t.here.unset
let is_present t symbol = Set.mem symbol t.here.present

let forget t symbols =
  go_on t { t.here with present = Set.diff t.here.present symbols }
