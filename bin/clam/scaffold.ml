type error =
  | Already_exists of Path.t
  | Already_a_package of Path.t
  | Invalid_name of string
  | Git_failed of Path.t

let ( let* ) = Result.bind

let hello =
  {|module stdio = #include "<stdio.h>";

int main() {
    stdio::puts(c"hello, world");
    return 0;
}
|}

(* Git *)

type outcome = Succeeded | Failed

(* Only its errors are shown, if anything is. *)
type errors = Shown | Hidden

let run_git git directory errors args =
  Fs.in_directory directory @@ fun () ->
  let null = Unix.openfile "/dev/null" [ O_RDWR; O_CLOEXEC ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close null) @@ fun () ->
  let stderr = match errors with Shown -> Unix.stderr | Hidden -> null in
  let pid = Programs.start git args ~stdin:null ~stdout:null ~stderr in
  match Unix.waitpid [] pid with
  | _, WEXITED 0 -> Succeeded
  | _, (WEXITED _ | WSIGNALED _ | WSTOPPED _) -> Failed

(* A package can be used without git, so it need not be installed. *)
let make_repository directory =
  match Programs.find "git" with
  | None -> Ok ()
  | Some git -> (
      let git = Path.join (Fs.working_directory ()) git in
      match run_git git directory Hidden [ "rev-parse" ] with
      | Succeeded -> Ok ()
      | Failed -> (
          match run_git git directory Shown [ "init"; "--quiet" ] with
          | Succeeded -> Ok ()
          | Failed -> Error (Git_failed directory)))

let ignores_target text =
  String.split_on_char '\n' text
  |> List.exists (fun line ->
      match String.trim line with
      | "target" | "target/" | "/target" | "/target/" -> true
      | _ -> false)

let ignore_target directory =
  let path = Path.(directory / ".gitignore") in
  let text = if Fs.exists path then Fs.read path else "" in
  if not (ignores_target text) then
    let separator =
      if text = "" || String.ends_with ~suffix:"\n" text then "" else "\n"
    in
    Fs.write path (Format.asprintf "%s%starget/\n" text separator)

(* Packages *)

let directory_name directory =
  let directory =
    if Fs.exists directory then Fs.canonicalize directory else directory
  in
  Path.file_name directory |> Option.value ~default:(Path.to_string directory)

let package_name ~name directory =
  let text =
    match name with Some name -> name | None -> directory_name directory
  in
  Manifest.Name.of_string text |> Option.to_result ~none:(Invalid_name text)

let write_main directory =
  let path = Path.join directory Project.main_file in
  if not (Fs.exists path) then (
    Option.iter Fs.make_directory (Path.parent path);
    Fs.write path hello)

(* The manifest is last, so that `init` can be run again if a step fails. *)
let init ~name directory =
  let manifest = Path.(directory / Manifest.file_name) in
  if Fs.exists manifest then Error (Already_a_package manifest)
  else
    let* name = package_name ~name directory in
    Fs.make_directory directory;
    write_main directory;
    let* () = make_repository directory in
    ignore_target directory;
    Fs.write manifest (Manifest.print { package = { name } });
    Ok name

let create ~name directory =
  if Fs.exists directory then Error (Already_exists directory)
  else init ~name directory

let pp_error ppf = function
  | Already_exists path ->
      Format.fprintf ppf
        "`%a` already exists\n\
        \    = help: use `clam init` to create a package in a directory that \
         exists"
        Path.pp path
  | Already_a_package manifest ->
      Format.fprintf ppf "`%a` already exists" Path.pp manifest
  | Invalid_name name ->
      Format.fprintf ppf
        "invalid package name `%s`\n\
        \    = note: %s\n\
        \    = help: choose a name with `--name`"
        name Manifest.Name.rule
  | Git_failed directory ->
      Format.fprintf ppf "`git init` failed in `%a`" Path.pp directory
