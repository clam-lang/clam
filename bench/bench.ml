(* Measures how long the compiler takes, and how much it allocates.

     dune exec --root . bench/bench.exe                   prints a table
     dune exec --root . bench/bench.exe -- --json FILE    writes JSON too
     dune exec --root . bench/bench.exe -- --only stages  measures one group
     dune exec --root . bench/bench.exe -- --check        measures nothing

   There are two groups. `stages` takes one program with something of
   everything as far as each function of {!Driver} goes. Each stage does the
   work of those before it too, so the first that got slower is the one to look
   at:

     stages/parse  stages/resolve  stages/check  stages/lower  stages/compile

   `scaling` compiles programs with more and more of one construct. The time
   should double with the number:

     scaling/functions/250  scaling/functions/500  scaling/functions/1000

   Before anything is measured, each program is compiled once to see that it
   still compiles, or has the errors that it should. `--check` does only that,
   and is a part of `dune runtest`. *)

open Bechamel
open Cmdliner

type benchmark = {
  name : string;
  expected : Programs.expected;
  run : unit -> (Driver.source list * bool, Driver.failure) result;
      (** the files that were read, and whether there is an output *)
}

let options project_root : Driver.options =
  {
    project_root;
    include_paths = [];
    defines = [];
    verify = false;
    line_directives = false;
  }

let simplify result =
  Result.map
    (fun ({ sources; output } : _ Driver.outcome) ->
      (sources, Option.is_some output))
    result

(* Writes the files of a program to a directory of its own in [directory], and
   gives the options to compile it with and the path of its `main.clm`. *)
let write_program directory name (program : Programs.t) =
  let root = Path.(directory / name) in
  Fs.make_directory root;
  List.iter (fun (file, text) -> Fs.write Path.(root / file) text) program.files;
  (options root, Path.(root / "main.clm"))

let compile options path () = Driver.compile options Module path |> simplify

let stages directory size =
  let program = Programs.mixed size in
  let options, path = write_program directory "mixed" program in
  let stage name run =
    { name = "stages/" ^ name; expected = program.expected; run }
  in
  [
    stage "parse" (fun () -> Driver.parse options path |> simplify);
    stage "resolve" (fun () -> Driver.resolve options path |> simplify);
    stage "check" (fun () -> Driver.check options path |> simplify);
    stage "lower" (fun () -> Driver.lower options path |> simplify);
    stage "compile" (compile options path);
  ]

let scaling directory ({ name; sizes; program } : Programs.construct) =
  sizes
  |> List.map @@ fun size ->
     let program = program size in
     let options, path =
       write_program directory (Format.asprintf "%s-%d" name size) program
     in
     {
       name = Format.asprintf "scaling/%s/%d" name size;
       expected = program.expected;
       run = compile options path;
     }

let mixed_size = 50

let benchmarks directory =
  stages directory mixed_size
  @ List.concat_map (scaling directory) Programs.constructs

(* A benchmark of a program that no longer compiles measures something else
   than it says. *)
let check { name; expected; run } =
  let fail message = failwith (Format.asprintf "%s: %s" name message) in
  match run () with
  | Error message -> fail message
  | Ok (sources, has_output) -> (
      let errors =
        List.concat_map (fun (s : Driver.source) -> s.diagnostics) sources
        |> List.filter Source.Diagnostic.is_error
        |> List.length
      in
      match expected with
      | Compiles when has_output && errors = 0 -> ()
      | Errors n when (not has_output) && errors = n -> ()
      | Compiles -> fail (Format.asprintf "does not compile: %d errors" errors)
      | Errors n -> fail (Format.asprintf "expected %d errors, got %d" n errors)
      )

(* Bechamel's own measures of this read [Gc.quick_stat], which in OCaml 5 does
   not count what was allocated since the last minor collection. *)
module Allocated = struct
  type witness = unit

  let label () = "allocated"
  let unit () = "words"
  let make () = ()
  let load () = ()
  let unload () = ()

  let get () =
    let minor, promoted, major = Gc.counters () in
    minor +. major -. promoted
end

let time = Toolkit.Instance.monotonic_clock

let allocated =
  Measure.(instance (module Allocated) (register (module Allocated)))

type measured = { name : string; nanoseconds : float; allocated_words : float }

let measure ~quota { name; run; _ } =
  let test = Test.make ~name (Staged.stage run) in
  let configuration =
    Benchmark.cfg ~quota:(Time.second quota) ~stabilize:false ()
  in
  let analysis =
    Analyze.ols ~r_square:false ~bootstrap:0 ~predictors:[| Measure.run |]
  in
  match Test.elements test with
  | [ test ] ->
      let samples = Benchmark.run configuration [ time; allocated ] test in
      let estimate instance =
        match Analyze.OLS.estimates (Analyze.one analysis instance samples) with
        | Some [ estimate ] -> estimate
        | Some _ | None -> failwith (Format.asprintf "%s: too few samples" name)
      in
      {
        name;
        nanoseconds = estimate time;
        allocated_words = estimate allocated;
      }
  | _ -> failwith "one test has one element"

let print { name; nanoseconds; allocated_words } =
  Format.printf "%-36s %10.2f ms %10.3f Mwords@." name (nanoseconds /. 1e6)
    (allocated_words /. 1e6)

let to_json measured =
  `List
    (List.map
       (fun { name; nanoseconds; allocated_words } ->
         `Assoc
           [
             ("name", `String name);
             ("nanoseconds", `Float nanoseconds);
             ("allocated_words", `Float allocated_words);
           ])
       measured)

(* Runs [f] with a new directory, which is removed afterwards. *)
let with_directory f =
  let directory = Filename.temp_dir "clam-bench" "" in
  let rec remove path =
    if Sys.is_directory path then (
      Array.iter
        (fun name -> remove (Filename.concat path name))
        (Sys.readdir path);
      Sys.rmdir path)
    else Sys.remove path
  in
  Fun.protect
    ~finally:(fun () -> remove directory)
    (fun () -> f (Path.of_string directory))

let run_benchmarks only_check only quota json =
  with_directory @@ fun directory ->
  let benchmarks =
    benchmarks directory
    |> List.filter (fun ({ name; _ } : benchmark) ->
        String.starts_with ~prefix:only name)
  in
  if List.is_empty benchmarks then
    failwith (Format.asprintf "no benchmark starts with `%s`" only);
  List.iter check benchmarks;
  if not only_check then
    let measured =
      List.map
        (fun benchmark ->
          let measured = measure ~quota benchmark in
          print measured;
          measured)
        benchmarks
    in
    Option.iter
      (fun path ->
        Yojson.Safe.pretty_to_string (to_json measured) ^ "\n"
        |> Fs.write (Path.of_string path))
      json

let run only_check only quota json =
  match run_benchmarks only_check only quota json with
  | () -> Ok ()
  | exception Failure message -> Error message

let only_check =
  Arg.(
    value & flag
    & info [ "check" ]
        ~doc:"Only see that each program still compiles. Measure nothing.")

let only =
  Arg.(
    value & opt string ""
    & info [ "only" ] ~docv:"PREFIX"
        ~doc:
          "Take only the benchmarks whose name starts with $(docv), as \
           `scaling/modules`.")

let quota =
  Arg.(
    value & opt float 1.
    & info [ "quota" ] ~docv:"SECONDS"
        ~doc:"Repeat each benchmark for about $(docv).")

let json =
  Arg.(
    value
    & opt (some string) None
    & info [ "json" ] ~docv:"FILE" ~doc:"Write the results to $(docv) too.")

(* As in `clamc`. *)
let () = Gc.set { (Gc.get ()) with space_overhead = 200 }

let () =
  Cmd.v
    (Cmd.info "bench" ~doc:"Measure the compiler.")
    Term.(const run $ only_check $ only $ quota $ json)
  |> Cmd.eval_result |> exit
