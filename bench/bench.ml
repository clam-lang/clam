(* Measures how long the compiler takes, and how much it allocates.

     dune exec --root . bench/bench.exe                   prints a table
     dune exec --root . bench/bench.exe -- --json FILE    writes JSON too
     dune exec --root . bench/bench.exe -- --only stages  measures one group
     dune exec --root . bench/bench.exe -- --check        measures nothing

   There are three groups. `stages` takes one program with something of
   everything through more and more of the compiler. Each stage does the work of
   those before it too, so the first that got slower is the one to look at:

     stages/parse     the lexer and the parser
     stages/resolve   and the names and the types of what is declared
     stages/check     and the types in functions
     stages/lower     and Core, with `Mono`
     stages/print     and the text of Core, as `--emit-core` prints it
     stages/compile   and the C, with what clang says about it, but no text of
                      Core

   `scaling` compiles programs with more and more of one construct, to find a
   cost that grows faster than the program:

     scaling/functions/250  scaling/functions/500  scaling/functions/1000

   `recheck` checks `main.clm` again after a small edit to it, as the language
   server does after each change, and measures only that check:

     recheck/interfaces/100  recheck/interfaces/200  recheck/interfaces/400

   A run is what `clamc` does for a file, with the text of each diagnostic. It
   leaves out the start of the process and `clang -E -v`, which is asked only once
   in a process.

   Before anything is measured, each program is compiled once to see that it
   still compiles, or has the errors that it should. `--check` does only that,
   and is a part of `dune runtest`. *)

open Bechamel
open Cmdliner

type result = {
  diagnostics : Source.Diagnostic.t list;  (** of every file that was read *)
  has_output : bool;
}

type benchmark = {
  name : string;
  directory : Path.t;  (** where the program is, and where [run] has to run *)
  expected : Programs.expected;
  run : unit -> (result, Driver.failure) Result.t;
}

(* The programs are compiled from their own directory, as `clamc main.clm` is.
   The driver still makes some paths absolute, so a longer `TMPDIR` allocates a
   little more. *)
let options : Driver.options =
  {
    project_root = Path.here;
    include_paths = [];
    defines = [];
    header_directories = C_compiler.(header_directories clang);
    verify = false;
    line_directives = false;
    constexpr_steps = Core_eval.default_steps;
    constexpr_depth = Core_eval.default_depth;
  }

let main = Path.of_string "main.clm"

(* `clamc` prints this text. For a program with many errors it is most of the
   work. *)
let render ({ path; text; diagnostics } : Driver.source) =
  let file = Report.file ~name:path text in
  List.iter
    (fun diagnostic ->
      ignore (Sys.opaque_identity (Report.render file diagnostic)))
    diagnostics

let render_outcome ({ sources; output } : _ Driver.outcome) =
  List.iter render sources;
  {
    diagnostics =
      List.concat_map (fun (s : Driver.source) -> s.diagnostics) sources;
    has_output = Option.is_some output;
  }

let compile () = Driver.compile options Module main |> Result.map render_outcome

(* The check with nothing after it. [Driver.check] makes Core too, as that can
   find errors. Whether there would be an output is not known here. *)
let analyse () =
  Driver.analyse options ~open_files:Driver.Open_files.none main
  |> Result.map (fun ({ diagnostics; _ } : Driver.analysis) ->
      { diagnostics; has_output = true })

let print_core () =
  let print core =
    ignore (Sys.opaque_identity (Format.asprintf "%a" Core_text.pp core))
  in
  Driver.lower options main
  |> Result.map (fun outcome ->
      Option.iter
        (fun ({ core; functors; files = _ } : Driver.lowered) ->
          print core;
          Option.iter print functors)
        outcome.Driver.output;
      render_outcome outcome)

(* Writes the files of a program to a directory of its own in [directory], and
   gives that. *)
let write_program directory name (program : Programs.t) =
  let root = Path.(directory / name) in
  Fs.make_directory root;
  List.iter (fun (file, text) -> Fs.write Path.(root / file) text) program.files;
  root

let stages directory size =
  let program = Programs.mixed size in
  let directory = write_program directory "mixed" program in
  let stage name run =
    { name = "stages/" ^ name; directory; expected = program.expected; run }
  in
  let up_to stop () = stop options main |> Result.map render_outcome in
  [
    stage "parse" (up_to Driver.parse);
    stage "resolve" (up_to Driver.resolve);
    stage "check" analyse;
    stage "lower" (up_to Driver.lower);
    stage "print" print_core;
    stage "compile" compile;
  ]

let scaling directory ({ name; sizes; program } : Programs.construct) =
  sizes
  |> List.map @@ fun size ->
     let program = program size in
     let directory =
       write_program directory (Format.asprintf "%s-%d" name size) program
     in
     {
       name = Format.asprintf "scaling/%s/%d" name size;
       directory;
       expected = program.expected;
       run = compile;
     }

(* Each run checks [main.clm] as the language server does, with the text that the
   editor has, and the other of the two texts each time. So every run is the
   check after an edit, and the first check, before the edit, is the one that
   [check] makes. The C headers that were read stay in the cache between runs,
   and what was made of each interface in the store, as in the server. *)
let recheck directory ({ name; sizes; program; edited_main } : Programs.edited)
    =
  sizes
  |> List.map @@ fun size ->
     let program = program size in
     let directory =
       write_program directory
         (Format.asprintf "recheck-%s-%d" name size)
         program
     in
     let texts =
       [| Fs.read Path.(directory / "main.clm"); edited_main size |]
     in
     let header_directories = options.header_directories in
     let header_cache = C_headers.Cache.create () in
     let interface_store = Interface_artifact.Store.create () in
     let runs = ref 0 in
     let run () =
       let text = texts.(!runs mod 2) in
       incr runs;
       Semantic.Workspace.check ~header_directories ~header_cache
         ~interface_store
         ~open_files:[ { path = main; text } ]
         main
       |> Result.map (fun ({ diagnostics; _ } : Driver.analysis) ->
           { diagnostics; has_output = true })
     in
     {
       name = Format.asprintf "recheck/%s/%d" name size;
       directory;
       expected = program.expected;
       run;
     }

let mixed_size = 100

let benchmarks directory =
  stages directory mixed_size
  @ List.concat_map (scaling directory) Programs.constructs
  @ List.concat_map (recheck directory) Programs.edited

(* A benchmark of a program that no longer compiles measures something else
   than it says. *)
let check { name; directory; expected; run } =
  let fail message = failwith (Format.asprintf "%s: %s" name message) in
  match Fs.in_directory directory run with
  | Error message -> fail message
  | Ok { diagnostics; has_output } -> (
      (* Counted once, for the check and its message. *)
      let count = (List.length [@alert "-slow_search"]) diagnostics in
      let all_errors = List.for_all Source.Diagnostic.is_error diagnostics in
      match expected with
      | Compiles when has_output && count = 0 -> ()
      | Errors n when (not has_output) && all_errors && count = n -> ()
      | Compiles ->
          fail
            (Format.asprintf "does not compile without diagnostics: %d" count)
      | Errors n -> fail (Format.asprintf "expected %d errors, got %d" n count))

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

let measure ~quota { name; directory; run; _ } =
  Fs.in_directory directory @@ fun () ->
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
        Measured.name;
        nanoseconds = estimate time;
        allocated_words = estimate allocated;
      }
  | _ -> failwith "one test has one element"

let print ({ name; nanoseconds; allocated_words } : Measured.t) =
  Format.printf "%-36s %10.2f ms %10.3f Mwords@." name (nanoseconds /. 1e6)
    (allocated_words /. 1e6)

(* Runs [f] with a new directory, which is removed afterwards, also if the user
   stops the run. *)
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
        Measured.to_json measured ^ "\n" |> Fs.write (Path.of_string path))
      json

let run only_check only quota json =
  match run_benchmarks only_check only quota json with
  | () -> Ok ()
  | exception (Failure message | Sys_error message) -> Error message
  | exception Sys.Break -> Error "interrupted"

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

(* So that Ctrl-C raises, and the directory is removed. *)
let () = Sys.catch_break true

(* As in `clamc`. *)
let () = Gc.set { (Gc.get ()) with space_overhead = 200 }

let () =
  Cmd.v
    (Cmd.info "bench" ~doc:"Measure the compiler.")
    Term.(const run $ only_check $ only $ quota $ json)
  |> Cmd.eval_result |> exit
