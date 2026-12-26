type options = {
  include_paths : Path.t list;
  defines : string list;
  verify : bool;
  library_paths : Path.t list;
  libraries : string list;
}

type t = {
  compiler : Path.t;
  build_dir : Path.t;
  options : options;
  root : Driver.scanned;
  others : Driver.scanned list;
  output : Path.t;
}

(* What the names of a module's files start with. Two modules of a program can
   have the same name, so it has a digest of the path. *)
let base ({ implementation; _ } : Driver.scanned) =
  let digest = Digest.to_hex (Digest.string (Path.to_string implementation)) in
  match Path.file_stem implementation with
  | Some name -> Format.asprintf "%s-%s" name (String.take 8 digest)
  | None -> failwith "a module's file has no name"

let runtime = "runtime"
let header t = Path.(t.build_dir / "clam.h")
let c_file t base = Path.(t.build_dir / (base ^ ".c"))
let warnings_file t base = Path.(t.build_dir / (base ^ ".warnings"))
let object_file t base = Path.(t.build_dir / (base ^ ".o"))
let modules t = t.root :: t.others
let warnings t = List.map (fun m -> warnings_file t (base m)) (modules t)

(* No file has this name. The target stands for the C of the modules. *)
let checked t = Path.(t.build_dir / "modules.checked")

(* Rules *)

(* What a module's step gives `clamc`. *)
let role = Ninja.var "role"
let warnings_to = Ninja.var "warnings"

let clamc_rule { compiler; options = { include_paths; defines; verify; _ }; _ }
    =
  let features = if verify then [ "verify-intermediate-code" ] else [] in
  Ninja.(
    rule ~name:"clamc" ~restat:true
      [
        paths [ compiler ];
        inputs;
        flag "-o" output;
        flag "--depfile" depfile;
        flag "--warnings" (value warnings_to);
        words [ "--own-errors" ];
        value role;
        paths ~prefix:"-I" include_paths;
        words ~prefix:"-D" defines;
        words ~prefix:"-f" features;
      ])

(* Writes what a program needs once. *)
let runtime_rule t name =
  let option = Ninja.words ~prefix:"--" [ name ] in
  Ninja.(
    rule ~name ~restat:true
      ~description:[ words [ "clamc" ]; option ]
      [ paths [ t.compiler ]; option; flag "-o" output ])

(* The macros of `-D` are in the C. *)
let cc_rule { options = { include_paths; _ }; _ } =
  Ninja.(
    rule ~name:"cc"
      [
        words ("cc" :: C_backend.compiler_flags);
        paths ~prefix:"-I" include_paths;
        flag "-c" inputs;
        flag "-o" output;
        words [ "-MD" ];
        flag "-MF" depfile;
      ])

let link_rule { options = { library_paths; libraries; _ }; _ } =
  Ninja.(
    rule ~name:"link"
      ~description:[ words [ "link" ]; output ]
      [
        words [ "cc" ];
        flag "-o" output;
        inputs;
        paths ~prefix:"-L" library_paths;
        words ~prefix:"-l" libraries;
      ])

(* Steps *)

(* The header has to be there for the first build. After that the depfile says
   which files include it. *)
let compile_c t cc base =
  Ninja.build cc ~output:(object_file t base)
    ~order_only:[ header t ]
    [ c_file t base ]

(* What a module includes is an input too, and not only in the depfile, so that
   an interface which is new is noticed. *)
let compile t clamc ~options
    ({ implementation; interfaces; _ } as scanned : Driver.scanned) =
  let base = base scanned in
  let warnings = warnings_file t base in
  Ninja.build clamc ~output:(c_file t base) ~also:[ warnings ]
    ~implicit:(interfaces @ [ t.compiler ])
    ~set:[ (role, options); (warnings_to, [ Ninja.paths [ warnings ] ]) ]
    [ implementation ]

let write_runtime t name ~output =
  Ninja.build (runtime_rule t name) ~output ~implicit:[ t.compiler ] []

let check t =
  List.map (fun m -> c_file t (base m)) (modules t)
  |> Ninja.phony ~output:(checked t)

let link t =
  List.map base (modules t) @ [ runtime ]
  |> List.map (object_file t)
  |> Ninja.build (link_rule t) ~output:t.output

let ninja t =
  let clamc = clamc_rule t in
  let cc = cc_rule t in
  let compile_module ~options scanned =
    [ compile t clamc ~options scanned; compile_c t cc (base scanned) ]
  in
  compile_module t.root ~options:[ Ninja.words [ "--root" ] ]
  @ List.concat_map (compile_module ~options:[]) t.others
  @ [
      write_runtime t "runtime-header" ~output:(header t);
      write_runtime t "runtime" ~output:(c_file t runtime);
      compile_c t cc runtime;
      check t;
      link t;
    ]
  |> Ninja.to_string
       ~comment:"Written by clam. It is written again by each build."
       ~required_version:"1.11" ~build_dir:t.build_dir ~default:t.output
