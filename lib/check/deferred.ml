module Diagnostic = Source.Diagnostic
module Diagnostics = Source.Diagnostics
module Span = Source.Span

type exit = { at : Span.t option; found : Diagnostic.t list }

(* How many exits have a diagnostic, and the first of them. *)
type at_exits = { exits_with_it : int; first : exit }

type t = {
  check : unit -> Typed.stmt list;
  reached : Flow.facts;
  mutable exits : exit list;  (** the last one first *)
}

let create (st : State.t) check =
  { check; reached = Flow.here st.flow; exits = [] }

let run_one (st : State.t) ~at deferred =
  if Flow.is_reachable st.flow then (
    let body, found = Diagnostics.collecting st.diagnostics deferred.check in
    deferred.exits <- { at; found } :: deferred.exits;
    body)
  else []

let run st ~at deferred = List.concat_map (run_one st ~at) deferred

(* What is wrong with the statement by itself, if it ran where the `defer` is.
   The typed statements are dropped, and [st.flow] is left as it was. *)
let found_where_written (st : State.t) { check; reached; _ } =
  let here = Flow.here st.flow in
  Flow.go_on st.flow reached;
  let _, found = Diagnostics.collecting st.diagnostics check in
  Flow.go_on st.flow here;
  found

(* Two diagnostics are the same if they say the same at the same place. *)
module Same = Map.Make (struct
  type t = Diagnostic.location * string

  let compare = Stdlib.compare
end)

let same_as (diagnostic : Diagnostic.t) =
  (diagnostic.location, diagnostic.message)

let distinct diagnostics =
  let add ((seen, kept) as unchanged) diagnostic =
    let key = same_as diagnostic in
    if Same.mem key seen then unchanged
    else (Same.add key () seen, diagnostic :: kept)
  in
  let _, kept = List.fold ~init:(Same.empty, []) add diagnostics in
  List.rev kept

let left_at at (diagnostic : Diagnostic.t) =
  {
    diagnostic with
    related = diagnostic.related @ [ (at, "the deferred statement runs here") ];
  }

(* [written] is what is wrong with the statement by itself. A mistake that is
   there, and at every exit, has nothing to do with how the block is left:

     found at              reported
     ------------------    ----------------------------------------
     written, all exits    as it is
     some exits            an error, with the first of them shown
                           a warning is not reported
     all exits only        with the first of them shown *)
let report_found st ~written exits =
  let add_exit (count, at_exits) exit =
    let add at_exits diagnostic =
      Same.update (same_as diagnostic)
        (function
          | None -> Some { exits_with_it = 1; first = exit }
          | Some found ->
              Some { found with exits_with_it = found.exits_with_it + 1 })
        at_exits
    in
    (count + 1, List.fold ~init:at_exits add (distinct exit.found))
  in
  let exit_count, at_exits = List.fold ~init:(0, Same.empty) add_exit exits in
  let written =
    List.fold ~init:Same.empty
      (fun written diagnostic -> Same.add (same_as diagnostic) () written)
      written
  in
  let is_at_every_exit diagnostic =
    match Same.find_opt (same_as diagnostic) at_exits with
    | Some { exits_with_it; _ } -> exits_with_it = exit_count
    | None -> false
  in
  let is_everywhere diagnostic =
    Same.mem (same_as diagnostic) written && is_at_every_exit diagnostic
  in
  let applies diagnostic =
    Diagnostic.is_error diagnostic || is_at_every_exit diagnostic
  in
  let with_exit diagnostic =
    match Same.find_opt (same_as diagnostic) at_exits with
    | _ when is_everywhere diagnostic -> diagnostic
    | Some { first = { at = Some at; _ }; _ } -> left_at at diagnostic
    | Some { first = { at = None; _ }; _ } | None -> diagnostic
  in
  exits
  |> List.concat_map (fun { found; _ } -> found)
  |> distinct |> List.filter applies
  |> List.iter (fun diagnostic -> State.report st (with_exit diagnostic))

let report st deferred =
  let is_clean { found; _ } = List.is_empty found in
  match List.rev deferred.exits with
  | [] -> State.report_all st (found_where_written st deferred)
  | exits when List.for_all is_clean exits -> ()
  | exits -> report_found st ~written:(found_where_written st deferred) exits
