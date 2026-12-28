module Diagnostic = Source.Diagnostic
module Diagnostics = Source.Diagnostics
module Span = Source.Span

type exit = { at : Span.t option; found : Diagnostic.t list }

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

let is_same (a : Diagnostic.t) (b : Diagnostic.t) =
  a.location = b.location && String.equal a.message b.message

let distinct diagnostics =
  diagnostics
  |> List.fold ~init:[] (fun seen diagnostic ->
      if List.exists (is_same diagnostic) seen then seen else diagnostic :: seen)
  |> List.rev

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
  let is_in found diagnostic = List.exists (is_same diagnostic) found in
  let is_at_every_exit diagnostic =
    List.for_all (fun { found; _ } -> is_in found diagnostic) exits
  in
  let is_everywhere diagnostic =
    is_in written diagnostic && is_at_every_exit diagnostic
  in
  let applies diagnostic =
    Diagnostic.is_error diagnostic || is_at_every_exit diagnostic
  in
  let with_exit diagnostic =
    if is_everywhere diagnostic then diagnostic
    else
      exits
      |> List.find_opt (fun { found; _ } -> is_in found diagnostic)
      |> Option.and_then (fun { at; _ } -> at)
      |> Option.fold ~none:diagnostic ~some:(fun at -> left_at at diagnostic)
  in
  exits
  |> List.concat_map (fun { found; _ } -> found)
  |> distinct |> List.filter applies
  |> List.iter (fun diagnostic -> State.report st (with_exit diagnostic))

let conclude st deferred =
  let is_clean { found; _ } = List.is_empty found in
  match List.rev deferred.exits with
  | [] -> State.report_all st (found_where_written st deferred)
  | exits when List.for_all is_clean exits -> ()
  | exits -> report_found st ~written:(found_where_written st deferred) exits
