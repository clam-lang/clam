type options = {
  include_paths : string list;
  defines : string list;
  library_paths : string list;
  libraries : string list;
}

type t = {
  compiler : string;
  build_dir : string;
  options : options;
  root : Driver.scanned;
  others : Driver.scanned list;
  output : string;
}

(* Writing ninja *)

let escape ~special text =
  String.to_seq text
  |> Seq.map (fun c ->
      if List.mem c special then Format.asprintf "$%c" c else String.make 1 c)
  |> List.of_seq |> String.concat ""

(* In a `build` line. *)
let path = escape ~special:[ '$'; ' '; ':' ]
let paths list = List.map path list |> String.concat " "

(* A word of a command, for the shell and then for ninja. *)
let word text = escape ~special:[ '$' ] (Filename.quote text)
let words list = List.map word list |> String.concat " "
let flags letter values = List.map (Format.asprintf "-%s%s" letter) values

(* Two modules of a program can have the same name, so the files have a digest of
   the path in theirs. *)
let base t ({ implementation; _ } : Driver.scanned) =
  let digest = Digest.to_hex (Digest.string implementation) in
  let name = Filename.remove_extension (Filename.basename implementation) in
  Filename.concat t.build_dir
    (Format.asprintf "%s-%s" name (String.take 8 digest))

let runtime t = Filename.concat t.build_dir "runtime"
let header t = path (Filename.concat t.build_dir "clam.h")
let c_file base = path (base ^ ".c")
let warnings_file base = base ^ ".warnings"
let object_file base = path (base ^ ".o")

(* The header has to be there for the first build. After that the depfile says
   which files include it. *)
let compile_c t base =
  Format.asprintf "build %s: cc %s || %s\n" (object_file base) (c_file base)
    (header t)

(* What a module includes is an input too, and not only in the depfile, so that
   an interface which is new is noticed. *)
let compile t ~role (scanned : Driver.scanned) =
  let base = base t scanned in
  Format.asprintf
    "build %s | %s: clamc %s | %s\n  role = %s\n  warnings = %s\n%s"
    (c_file base)
    (path (warnings_file base))
    (path scanned.implementation)
    (paths (scanned.interfaces @ [ t.compiler ]))
    role
    (word (warnings_file base))
    (compile_c t base)

let compile_runtime t =
  let base = runtime t in
  let write file ~option =
    Format.asprintf "build %s: runtime | %s\n  option = %s\n" file
      (path t.compiler) option
  in
  String.concat ""
    [
      write (header t) ~option:"--runtime-header";
      write (c_file base) ~option:"--runtime";
      compile_c t base;
    ]

(* `restat` is for what clamc leaves as it was. *)
let clamc_rules { compiler; options = { include_paths; defines; _ }; _ } =
  Format.asprintf
    "rule clamc\n\
    \  command = %s $in -o $out --depfile $out.d --warnings $warnings \
     --own-errors $role %s\n\
    \  depfile = $out.d\n\
    \  deps = gcc\n\
    \  restat = 1\n\
    \  description = clamc $in\n\n\
     rule runtime\n\
    \  command = %s $option -o $out\n\
    \  restat = 1\n\
    \  description = clamc $option\n"
    (word compiler)
    (words (flags "I" include_paths @ flags "D" defines))
    (word compiler)

(* The macros of `-D` are in the C. *)
let cc_rule { options = { include_paths; _ }; _ } =
  Format.asprintf
    "rule cc\n\
    \  command = cc %s -c $in -o $out -MD -MF $out.d\n\
    \  depfile = $out.d\n\
    \  deps = gcc\n\
    \  description = cc $in\n"
    (words (C_backend.compiler_flags @ flags "I" include_paths))

let link_rule { options = { library_paths; libraries; _ }; _ } =
  Format.asprintf
    "rule link\n  command = cc -o $out $in %s\n  description = link $out\n"
    (words (flags "L" library_paths @ flags "l" libraries))

let modules t = t.root :: t.others
let warnings t = List.map (fun m -> warnings_file (base t m)) (modules t)
let checked t = Filename.concat t.build_dir "modules.checked"

(* No file has this name. The target stands for the C of the modules. *)
let check t =
  let files = List.map (fun m -> c_file (base t m)) (modules t) in
  Format.asprintf "build %s: phony %s\n"
    (path (checked t))
    (String.concat " " files)

let link t =
  let bases = List.map (base t) (modules t) @ [ runtime t ] in
  let objects = List.map object_file bases |> String.concat " " in
  Format.asprintf "build %s: link %s\ndefault %s\n" (path t.output) objects
    (path t.output)

let ninja t =
  [
    "# Written by clam. It is written again by each build.\n\
     ninja_required_version = 1.11\n";
    Format.asprintf "builddir = %s\n" (escape ~special:[ '$' ] t.build_dir);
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
