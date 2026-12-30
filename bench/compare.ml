(* Compares what `bench.exe` measured of two versions of the compiler, and
   prints a report in Markdown. `against_base.sh` runs both.

     compare.exe --base base1.json,base2.json --head head1.json,head2.json

   Each file is one run of the suite. The fastest run of each benchmark counts,
   as other work on the machine only ever makes one slower.

     exit status 1   a benchmark allocates over 5% more
     exit status 0   anything else, also if one takes over 20% longer

   Allocations are the same in every run, so more of them comes from the change.
   A time can differ by that much for no reason, so it is only shown. *)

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

let fastest paths =
  List.concat_map read paths
  |> List.fold ~init:Names.empty (fun names (measured : Measured.t) ->
      Names.update measured.name
        (function
          | None -> Some measured | Some before -> Some (least before measured))
        names)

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

let table rows =
  let row { base; head; time; allocation } =
    Format.asprintf "| `%s` | %.3f | %.3f | %+.1f%% | %.2f | %.2f | %+.0f%% |"
      head.name
      (base.allocated_words /. 1e6)
      (head.allocated_words /. 1e6)
      (100. *. allocation) (base.nanoseconds /. 1e6) (head.nanoseconds /. 1e6)
      (100. *. time)
  in
  {|| Benchmark | Mwords before | after | | ms before | after | |
| --- | ---: | ---: | ---: | ---: | ---: | ---: ||}
  :: List.map row rows
  |> String.concat "\n"

let names measured =
  Names.bindings measured
  |> List.map (fun (name, _) -> Format.asprintf "`%s`" name)
  |> String.concat ", "

(* Whether a benchmark that allocates more fails. *)
type mode = Fail | Report_only

let report mode ~base ~head =
  let only_in a b = Names.filter (fun name _ -> not (Names.mem name b)) a in
  let compared =
    Names.merge
      (fun _ base head ->
        match (base, head) with
        | Some base, Some head -> Some (compare_one base head)
        | Some _, None | None, Some _ | None, None -> None)
      base head
    |> Names.bindings
    |> List.map (fun (_, compared) -> compared)
  in
  if List.is_empty compared then
    failwith "no benchmark is in both the base and the head";
  let count f = List.length (List.filter f compared) in
  let total = List.length compared in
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
      (match mode with
      | Fail -> None
      | Report_only ->
          Some
            "`bench/` has changed, so the two may not measure the same, and \
             this does not fail.");
      (if List.is_empty changed then None else Some (table changed));
      (let added = only_in head base in
       if Names.is_empty added then None else Some ("New: " ^ names added));
      (let removed = only_in base head in
       if Names.is_empty removed then None
       else Some ("Removed: " ^ names removed));
      Some
        (Format.asprintf
           {|<details><summary>All benchmarks</summary>

%s

</details>|}
           (table compared));
    ]
  in
  print_endline (List.filter_map Fun.id paragraphs |> String.concat "\n\n");
  match mode with Fail when more > 0 -> 1 | Fail | Report_only -> 0

let run mode base head =
  match report mode ~base:(fastest base) ~head:(fastest head) with
  | status -> Ok status
  | exception (Failure message | Sys_error message) -> Error message

let files name =
  Arg.(
    required
    & opt (some (list string)) None
    & info [ name ] ~docv:"FILES"
        ~doc:
          (Format.asprintf "What was measured of the %s, separated by commas."
             name))

let mode =
  Arg.(
    value
    & vflag Fail
        [
          ( Report_only,
            info [ "report-only" ]
              ~doc:"Never fail. For when the benchmarks themselves changed." );
        ])

let () =
  Cmd.v
    (Cmd.info "compare" ~doc:"Compare two versions of the compiler.")
    Term.(const run $ mode $ files "base" $ files "head")
  |> Cmd.eval_result' |> exit
