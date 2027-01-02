type options = {
  include_paths : Path.t list;
  defines : string list;
  verify : bool;
  constexpr_steps : int option;
  constexpr_depth : int option;
  library_paths : Path.t list;
  libraries : string list;
  c_compiler : C_compiler.t;
  c_flags : string list;
}

type t = {
  compiler : Path.t;
  build_dir : Path.t;
  project_root : Path.t;
  options : options;
  root : Driver.scanned;
  others : Driver.scanned list;
  output : Path.t;
}

(* Writing ninja *)

(* [text] with a `$` before each character of [special], as ninja escapes
   one. *)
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

(* What the names of a module's files start with: `main-3c4f3b90` for
   `main.clm`. Two modules of a program can have the same name, as `a/list.clm`
   and `b/list.clm`, so it has a part made from the path. *)
let base ({ implementation; _ } : Driver.scanned) =
  let digest = Digest.to_hex (Digest.string (Path.to_string implementation)) in
  match Path.file_stem implementation with
  | Some name -> Format.asprintf "%s-%s" name (String.take 8 digest)
  | None -> failwith "a module's file has no name"

let runtime = "runtime"
let header t = Path.(t.build_dir / "clam.h")
let c_file t base = Path.(t.build_dir / (base ^ ".c"))
let warnings_file t base = Path.(t.build_dir / (base ^ ".warnings"))
let errors_file t base = Path.(t.build_dir / (base ^ ".errors"))
let object_file t base = Path.(t.build_dir / (base ^ ".o"))

(* What the names of the C files of a module start with: `main`, and also
   `main.functors` if it applies a functor. *)
let functors_base ({ applies_functors; _ } as scanned : Driver.scanned) =
  if applies_functors then [ base scanned ^ ".functors" ] else []

let c_bases scanned = base scanned :: functors_base scanned

(* The step from the C of a module to its object. After `||` is what has to be
   there first and does not count as an input:

     build main.o: clang main.c || clam.h

   So `clam.h` is there for the first build. After that the depfile says which
   files include it. *)
let compile_c t base =
  Format.asprintf "build %s: clang %s || %s\n"
    (path (object_file t base))
    (path (c_file t base))
    (path (header t))

(* The two steps of a module. With shorter names, for `main.clm` that includes
   `counter`:

     build main.c | main.warnings: clamc main.clm | counter.clmi clamc
       role = --root
       warnings = 'main.warnings'
       errors = 'main.errors'
     build main.o: clang main.c || clam.h

   If `main.clm` applies a functor, the first step also makes
   `main.functors.c`, and there is a third step:

     build main.c | main.warnings main.functors.c: clamc main.clm | ...
     build main.o: clang main.c || clam.h
     build main.functors.o: clang main.functors.c || clam.h

   Before the colon is what the step makes, and after it what it reads. What is
   after a `|` is not on the command line.

   What a module includes is an input here, though the depfile has it too. The
   depfile is from the last build, and does not know of a `counter.clmi` that is
   new since then.

   `main.errors` is written only if the step fails, so ninja is not told of it. *)
let compile t ~role (scanned : Driver.scanned) =
  let base = base scanned in
  let functors = functors_base scanned |> List.map (c_file t) in
  Format.asprintf
    {|build %s | %s: clamc %s | %s
  role = %s
  warnings = %s
  errors = %s
%s|}
    (path (c_file t base))
    (paths (warnings_file t base :: functors))
    (path scanned.implementation)
    (paths (scanned.interfaces @ [ t.compiler ]))
    role
    (word (Path.to_string (warnings_file t base)))
    (word (Path.to_string (errors_file t base)))
    (List.map (compile_c t) (c_bases scanned) |> String.concat "")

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

(* The flag [name] with [given], as `-fconstexpr-steps=100`, if it was given. *)
let limit name given =
  match given with None -> [] | Some n -> [ Format.asprintf "%s=%d" name n ]

(* How `clamc` is run. It leaves a file as it is if the text would be the same.
   With `restat` ninja looks at the file again after the step, and skips the
   steps after it if it has not changed.

   It is told which C compiler to ask for the headers, as in `CLAM_CC='/opt/clang'
   clamc ...`. So that is a part of the command, and another one runs the step
   again. *)
let clamc_rules
    {
      compiler;
      project_root;
      options =
        {
          include_paths;
          defines;
          verify;
          constexpr_steps;
          constexpr_depth;
          c_compiler;
          _;
        };
      _;
    } =
  let compiler = word (Path.to_string compiler) in
  let environment =
    C_compiler.to_environment c_compiler
    |> Option.fold ~none:"" ~some:(fun (name, value) ->
        Format.asprintf "%s=%s " name (word value))
  in
  let features =
    (if verify then [ Flags.verify ] else [])
    @ limit Flags.constexpr_steps constexpr_steps
    @ limit Flags.constexpr_depth constexpr_depth
  in
  Format.asprintf
    {|rule clamc
  command = %s%s -g --project-root %s $in -o $out --depfile $out.d --warnings $warnings --own-errors $errors $role %s
  depfile = $out.d
  deps = gcc
  restat = 1
  description = clamc $in

rule runtime
  command = %s $option -o $out
  restat = 1
  description = clamc $option
|}
    environment compiler
    (word (Path.to_string project_root))
    (words
       (path_flags "I" include_paths @ flags "D" defines @ flags "f" features))
    compiler

(* How the C compiler is run. The macros of `-D` are not given, as they are in
   the C. This is a debug build:

   - `-O0` is given as the `clang` of nix optimizes without it.
   - `-gno-column-info` is given as a column would be that of the C. `#line`
     only gives a line. *)
let cc_rule { options = { include_paths; c_compiler; c_flags; _ }; _ } =
  Format.asprintf
    {|rule clang
  command = %s -g -gno-column-info -O0 %s -c $in -o $out -MD -MF $out.d
  depfile = $out.d
  deps = gcc
  description = clang $in
|}
    (word (C_compiler.name c_compiler))
    (words (C_backend.compiler_flags @ path_flags "I" include_paths @ c_flags))

let link_rule
    { options = { library_paths; libraries; c_compiler; c_flags; _ }; _ } =
  Format.asprintf
    {|rule link
  command = %s -o $out $in %s
  description = link $out
|}
    (word (C_compiler.name c_compiler))
    (words (c_flags @ path_flags "L" library_paths @ flags "l" libraries))

let c_flags_of_environment () =
  Sys.getenv_opt "CFLAGS" |> Option.value ~default:""
  |> String.split_on_char ' '
  |> List.concat_map (String.split_on_char '\t')
  |> List.filter (fun word -> not (String.equal word ""))

let modules t = t.root :: t.others
let warnings t = List.map (fun m -> warnings_file t (base m)) (modules t)
let errors t = List.map (fun m -> errors_file t (base m)) (modules t)
let check_target t = Path.(t.build_dir / "modules.checked")

(* The target for `clam check`: a name that stands for the C of all modules, and
   that no file has. *)
let check t =
  let files = List.map (fun m -> c_file t (base m)) (modules t) in
  Format.asprintf "build %s: phony %s\n" (path (check_target t)) (paths files)

(* The last step. Its output is what ninja makes if it is given no target. *)
let link t =
  let bases = List.concat_map c_bases (modules t) @ [ runtime ] in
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
