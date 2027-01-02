(* Checks each program twice with one store. Between the two, each artifact in the
   store is written to bytes and read again, by itself, as it would be with a file
   for each:

     main.clm     module left = #include "left";  module right = #include "right";
     left.clmi    module ord = #include "ord";
     right.clmi   module ord = #include "ord";

                  first check            second check
     left.names   -> ord <-              -> ord
     right.names         |-              -> a copy of ord

   One artifact alone shares nothing, so such a program is checked only once. Both
   checks must find the same. They do not if the compiler takes two values for two
   modules. *)

let options : Driver.options =
  {
    project_root = Path.here;
    include_paths = [];
    defines = [];
    header_directories = C_compiler.(header_directories clang);
    verify = false;
    constexpr_steps = Core_eval.default_steps;
    constexpr_depth = Core_eval.default_depth;
    line_directives = false;
  }

type stored = { path : Path.t; entry : Interface_artifact.Store.entry }

let stored_for store (file : Driver.file) =
  let path = Fs.canonicalize_file file.path in
  Interface_artifact.Store.find store path
  |> Option.map (fun entry -> { path; entry })

let replace_with_copy store { path; entry = { artifact; tree } } =
  let artifact : Interface_artifact.t =
    Marshal.from_string (Marshal.to_string artifact []) 0
  in
  Interface_artifact.Store.add store path { artifact; tree }

type outcome = Nothing_shared | Same | Different

let check header_cache root =
  let interface_store = Interface_artifact.Store.create () in
  let analyse () =
    Driver.analyse ~header_cache ~interface_store options
      ~open_files:Driver.Open_files.none root
  in
  match analyse () with
  | Error _ -> Nothing_shared
  | Ok first -> (
      match List.filter_map (stored_for interface_store) first.files with
      | [] | [ _ ] -> Nothing_shared
      | stored -> (
          List.iter (replace_with_copy interface_store) stored;
          let found ({ diagnostics; types; structs; _ } : Driver.analysis) =
            (diagnostics, types, structs)
          in
          match analyse () with
          | Ok second when Written_value.equal (found first) (found second) ->
              Same
          | Ok _ | Error _ -> Different))

(* How many of [paths] are in each directory, or in one inside it. *)
let files_in_directories paths =
  let rec add directory counts =
    let counts =
      String.Map.update directory
        (fun count -> Some (Option.value count ~default:0 + 1))
        counts
    in
    let parent = Filename.dirname directory in
    if parent = directory then counts else add parent counts
  in
  paths
  |> List.fold ~init:String.Map.empty (fun counts path ->
      add (Filename.dirname path) counts)

(* `m2 = pair(m1, m1)` and so on: each level of its type is twice the one before
   once it is written without sharing, which takes all the memory. *)
let is_too_deep_to_compare directory =
  String.equal (Filename.basename directory) "type_of_deep_argument"

(* Two artifacts and the root take three files. Without this, most of the time
   goes to the C headers of programs that are then left out. *)
let roots_with_artifacts paths =
  let counts = files_in_directories paths in
  paths
  |> List.filter (fun path ->
      let directory = Filename.dirname path in
      Filename.basename path = "main.clm"
      && String.Map.find directory counts >= 3
      && not (is_too_deep_to_compare directory))
  |> List.map Path.of_string

let () =
  let header_cache = C_headers.Cache.create () in
  let roots = roots_with_artifacts (List.tl (Array.to_list Sys.argv)) in
  let outcomes = List.map (fun root -> (root, check header_cache root)) roots in
  let different =
    List.filter_map
      (function
        | root, Different -> Some root | _, (Nothing_shared | Same) -> None)
      outcomes
  in
  List.iter
    (Format.printf "%a: a check with copies finds something else@." Path.pp)
    different;
  let is_shared = function
    | _, Nothing_shared -> false
    | _, (Same | Different) -> true
  in
  if not (List.exists is_shared outcomes) then (
    print_endline "no program has two artifacts";
    exit 1);
  if not (List.is_empty different) then exit 1
