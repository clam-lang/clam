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

(* Writing ninja *)

let escape ~special text =
  String.to_seq text
  |> Seq.map (fun c ->
      if String.contains special c then Format.asprintf "$%c" c
      else String.make 1 c)
  |> List.of_seq |> String.concat ""

(* In a `build` line. *)
let path path = Path.to_string path |> escape ~special:"$ :"
let paths list = List.map path list |> String.concat " "

(* A word of a command, for the shell and then for ninja. *)
let word text = escape ~special:"$" (Filename.quote text)
let words list = List.map word list |> String.concat " "
let flags letter values = List.map (Format.asprintf "-%s%s" letter) values
let path_flags letter paths = List.map Path.to_string paths |> flags letter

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

(* The header has to be there for the first build. After that the depfile says
   which files include it. *)
let compile_c t base =
  Format.asprintf "build %s: cc %s || %s\n"
    (path (object_file t base))
    (path (c_file t base))
    (path (header t))

(* What a module includes is an input too, and not only in the depfile, so that
   an interface which is new is noticed. *)
let compile t ~role (scanned : Driver.scanned) =
  let base = base scanned in
  Format.asprintf
    {|build %s | %s: clamc %s | %s
  role = %s
  warnings = %s
%s|}
    (path (c_file t base))
    (path (warnings_file t base))
    (path scanned.implementation)
    (paths (scanned.interfaces @ [ t.compiler ]))
    role
    (word (Path.to_string (warnings_file t base)))
    (compile_c t base)

let compile_runtime t =
  let write file ~option =
    Format.asprintf {|build %s: runtime | %s
  option = %s
|} (path file)
      (path t.compiler) option
  in
  String.concat ""
    [
      write (header t) ~option:"--runtime-header";
      write (c_file t runtime) ~option:"--runtime";
      compile_c t runtime;
    ]

(* `restat` is for what clamc leaves as it was. *)
let clamc_rules { compiler; options = { include_paths; defines; verify; _ }; _ }
    =
  let compiler = word (Path.to_string compiler) in
  let features = if verify then [ "verify-intermediate-code" ] else [] in
  Format.asprintf
    {|rule clamc
  command = %s -g $in -o $out --depfile $out.d --warnings $warnings --own-errors $role %s
  depfile = $out.d
  deps = gcc
  restat = 1
  description = clamc $in

rule runtime
  command = %s $option -o $out
  restat = 1
  description = clamc $option
|}
    compiler
    (words
       (path_flags "I" include_paths @ flags "D" defines @ flags "f" features))
    compiler

(* The macros of `-D` are in the C. A build is a debug build, and `-O0` is given
   as the `cc` of nix optimizes without it. A column would be that of the C, as
   `#line` only gives a line. *)
let cc_rule { options = { include_paths; _ }; _ } =
  Format.asprintf
    {|rule cc
  command = cc -g -gno-column-info -O0 %s -c $in -o $out -MD -MF $out.d
  depfile = $out.d
  deps = gcc
  description = cc $in
|}
    (words (C_backend.compiler_flags @ path_flags "I" include_paths))

let link_rule { options = { library_paths; libraries; _ }; _ } =
  Format.asprintf
    {|rule link
  command = cc -o $out $in %s
  description = link $out
|}
    (words (path_flags "L" library_paths @ flags "l" libraries))

let modules t = t.root :: t.others
let warnings t = List.map (fun m -> warnings_file t (base m)) (modules t)
let checked t = Path.(t.build_dir / "modules.checked")

(* No file has this name. The target stands for the C of the modules. *)
let check t =
  let files = List.map (fun m -> c_file t (base m)) (modules t) in
  Format.asprintf "build %s: phony %s\n" (path (checked t)) (paths files)

let link t =
  let bases = List.map base (modules t) @ [ runtime ] in
  let objects = List.map (object_file t) bases |> paths in
  Format.asprintf {|build %s: link %s
default %s
|} (path t.output) objects
    (path t.output)

let ninja t =
  [
    {|# Written by clam. It is written again by each build.
ninja_required_version = 1.11
|};
    Format.asprintf "builddir = %s\n"
      (Path.to_string t.build_dir |> escape ~special:"$");
    clamc_rules t;
    cc_rule t;
    link_rule t;
    String.concat ""
      (compile t ~role:"--root" t.root :: List.map (compile t ~role:"") t.others);
    compile_runtime t;
    check t;
    link t;
  ]
  |> String.concat "\n"
