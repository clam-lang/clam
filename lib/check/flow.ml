module Set = Symbol.Set
module Points = Map.Make (Int)

type reach = Reachable | Unreachable
type facts = { reach : reach; unset : Set.t; present : Set.t }
type point = int

type t = {
  mutable here : facts;
  mutable waiting : facts Points.t;  (** what holds at each [goto], joined *)
  mutable next : point;
}

let nothing = { reach = Reachable; unset = Set.empty; present = Set.empty }
let create () = { here = nothing; waiting = Points.empty; next = 0 }
let here t = t.here
let go_on t facts = t.here <- facts
let start t = go_on t nothing
let stop t = go_on t { t.here with reach = Unreachable }

let either a b =
  match (a.reach, b.reach) with
  | Unreachable, _ -> b
  | Reachable, Unreachable -> a
  | Reachable, Reachable ->
      {
        reach = Reachable;
        unset = Set.union a.unset b.unset;
        present = Set.inter a.present b.present;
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

let is_reachable t =
  match t.here.reach with Reachable -> true | Unreachable -> false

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
