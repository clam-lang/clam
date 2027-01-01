(* Compares what `bench.exe` measured of two versions of the compiler, and
   prints a report in Markdown. `against_base.sh` runs both.

     compare.exe --base base1.json,base2.json --head head1.json,head2.json

   Each file is one run of the suite. The fastest run of each benchmark counts,
   as other work on the machine only ever makes one slower.

   With `--json` it prints what was measured of both on one line, for the
   history in https://github.com/clam-lang/perf:

     { "benchmarks_changed": false, "base": [ ... ], "head": [ ... ] }

   Allocations are nearly the same in every run, so 5% more is from the change.
   A time can differ by more for no reason, so only 20% is pointed out. A
   slowdown is no failure: the exit status is 0. *)

open Cmdliner
module Names = Map.Make (String)

let allocation_limit = 0.05
let time_limit = 0.2

let least (a : Measured.t) (b : Measured.t) : Measured.t =
  {
    name = a.name;
    nanoseconds = Float.min a.nanoseconds b.nanoseconds;
    allocated_words = Float.min a.allocated_words b.allocated_words;
  }

let read path =
  match Measured.of_json (Fs.read (Path.of_string path)) with
  | Ok measured -> measured
  | Error message -> failwith (Format.asprintf "%s: %s" path message)

(* In the order of the suite. All runs are of one executable, so the first has
   the names that all have. *)
let fastest paths =
  let runs = List.map read paths in
  let least_of =
    List.concat runs
    |> List.fold ~init:Names.empty (fun names (measured : Measured.t) ->
        Names.update measured.name
          (function
            | None -> Some measured
            | Some before -> Some (least before measured))
          names)
  in
  match runs with
  | [] -> []
  | first :: _ ->
      List.map (fun (m : Measured.t) -> Names.find m.name least_of) first

let by_name measured =
  List.map (fun (m : Measured.t) -> (m.name, m)) measured |> Names.of_list

type compared = {
  base : Measured.t;
  head : Measured.t;
  time : float;  (** how much more the head has: 0.1 for 10% *)
  allocation : float;
}

let compare_one (base : Measured.t) (head : Measured.t) =
  let growth ~from into = (into /. from) -. 1. in
  {
    base;
    head;
    time = growth ~from:base.nanoseconds head.nanoseconds;
    allocation = growth ~from:base.allocated_words head.allocated_words;
  }

(* A change that rounds to nothing is `+0`, and not `-0`. *)
let percent ~decimals change =
  let scale = 10. ** float_of_int decimals in
  let rounded = Float.round (100. *. change *. scale) /. scale in
  Format.asprintf "%+.*f%%" decimals (rounded +. 0.)

let table rows =
  let row { base; head; time; allocation } =
    Format.asprintf "| `%s` | %.3f | %.3f | %s | %.2f | %.2f | %s |" head.name
      (base.allocated_words /. 1e6)
      (head.allocated_words /. 1e6)
      (percent ~decimals:1 allocation)
      (base.nanoseconds /. 1e6) (head.nanoseconds /. 1e6)
      (percent ~decimals:0 time)
  in
  {|| Benchmark | Mwords before | after | | ms before | after | |
| --- | ---: | ---: | ---: | ---: | ---: | ---: ||}
  :: List.map row rows
  |> String.concat "\n"

let names measured =
  List.map (fun (m : Measured.t) -> Format.asprintf "`%s`" m.name) measured
  |> String.concat ", "

(* Whether `bench/` is the same in the base and the head. *)
type suite = Same | Changed

let report suite ~base ~head =
  let only_in a b =
    let others = by_name b in
    List.filter (fun (m : Measured.t) -> not (Names.mem m.name others)) a
  in
  let base_by_name = by_name base in
  let compared =
    List.filter_map
      (fun (head : Measured.t) ->
        Names.find_opt head.name base_by_name
        |> Option.map (fun base -> compare_one base head))
      head
  in
  if List.is_empty compared then
    failwith "no benchmark is in both the base and the head";
  (* Counted once each, to be printed. *)
  let count f =
    (List.length [@alert "-slow_search"]) (List.filter f compared)
  in
  let total = (List.length [@alert "-slow_search"]) compared in
  let more = count (fun c -> c.allocation > allocation_limit) in
  let slower = count (fun c -> c.time > time_limit) in
  let changed =
    List.filter
      (fun c ->
        Float.abs c.allocation > allocation_limit
        || Float.abs c.time > time_limit)
      compared
  in
  let paragraphs =
    [
      Some
        (if more = 0 then "**No benchmark allocates over 5% more.**"
         else
           Format.asprintf "**%d of %d benchmarks allocate over 5%% more.**"
             more total);
      (if slower = 0 then None
       else
         Some
           (Format.asprintf
              "%d of %d take over 20%% longer. Times also differ between runs \
               of the same compiler, so look at the allocations first."
              slower total));
      (match suite with
      | Same -> None
      | Changed ->
          Some "`bench/` has changed, so the two may not measure the same.");
      (if List.is_empty changed then None else Some (table changed));
      (let added = only_in head base in
       if List.is_empty added then None else Some ("New: " ^ names added));
      (let removed = only_in base head in
       if List.is_empty removed then None else Some ("Removed: " ^ names removed));
      Some
        (Format.asprintf
           {|<details><summary>All benchmarks</summary>

%s

</details>|}
           (table compared));
    ]
  in
  List.filter_map Fun.id paragraphs |> String.concat "\n\n"

let to_json suite ~base ~head =
  let changed = match suite with Same -> false | Changed -> true in
  `Assoc
    [
      ("benchmarks_changed", `Bool changed);
      ("base", Measured.to_yojson base);
      ("head", Measured.to_yojson head);
    ]
  |> Yojson.Safe.to_string

type format = Markdown | Json

let run format suite base head =
  let write = match format with Markdown -> report | Json -> to_json in
  match write suite ~base:(fastest base) ~head:(fastest head) with
  | text -> Ok (print_endline text)
  | exception (Failure message | Sys_error message) -> Error message

let files name =
  Arg.(
    required
    & opt (some (list string)) None
    & info [ name ] ~docv:"FILES"
        ~doc:
          (Format.asprintf "What was measured of the %s, separated by commas."
             name))

let suite =
  Arg.(
    value
    & vflag Same
        [
          ( Changed,
            info [ "benchmarks-changed" ]
              ~doc:"Say that the two may not measure the same." );
        ])

let format =
  Arg.(
    value
    & vflag Markdown
        [
          ( Json,
            info [ "json" ]
              ~doc:"Print what was measured as JSON, and not a report." );
        ])

let () =
  Cmd.v
    (Cmd.info "compare" ~doc:"Compare two versions of the compiler.")
    Term.(const run $ format $ suite $ files "base" $ files "head")
  |> Cmd.eval_result |> exit
