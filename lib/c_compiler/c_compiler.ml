type t = Clang | Asked_for of Process.program

let variable = "CLAM_CC"
let clang = Clang

let of_environment () =
  match Sys.getenv_opt variable with
  | None | Some "" -> Clang
  | Some text when String.contains text '/' ->
      let path = Path.join (Fs.working_directory ()) (Path.of_string text) in
      Asked_for (At path)
  | Some name -> Asked_for (On_path name)

let program = function
  | Clang -> Process.On_path "clang"
  | Asked_for program -> program

let name t =
  match program t with On_path name -> name | At path -> Path.to_string path

let to_environment = function
  | Clang -> None
  | Asked_for _ as t -> Some (variable, name t)

(* As an error names it. *)
let described t =
  match t with
  | Clang -> Format.asprintf "`%s`" (name t)
  | Asked_for _ ->
      Format.asprintf "`%s`, which `%s` asks for," (name t) variable

let find t =
  let problem text = Error (Format.asprintf "%s %s" (described t) text) in
  match program t with
  | On_path name when Option.is_none (Process.find_on_path name) ->
      problem "is not on the PATH"
  | At path when not (Fs.is_executable path) -> problem "is not a program"
  | On_path _ | At _ -> Ok ()

(* What the C compiler says about itself when it reads an empty file. There is a
   list in it like this one:

     #include <...> search starts here:
      /usr/local/include
      /usr/include
     End of search list.

   It is in English, whatever the user's language. *)
let verbose_output t =
  Trace_core.with_span ~__FILE__ ~__LINE__ "find header directories" @@ fun _ ->
  match
    Process.read_errors (program t)
      [ "-E"; "-v"; "-xc"; "/dev/null" ]
      ~set:[ ("LC_ALL", "C") ]
  with
  | output, Exited 0 -> Ok output
  | output, (Exited _ | Killed_by _) ->
      Error
        (Format.asprintf {|`%s -E -v` failed:
%s|} (name t) (String.trim output))

(* The directories in that list: the lines after the one that starts it, which
   have a space before the path. [None] if there is no such line. *)
let listed_directories output =
  let rec from_start = function
    | [] -> None
    | line :: rest when String.starts_with ~prefix:"#include <" line ->
        Some (directories rest)
    | _ :: rest -> from_start rest
  and directories = function
    | line :: rest when String.starts_with ~prefix:" " line ->
        Path.of_string (String.trim line) :: directories rest
    | _ -> []
  in
  from_start (String.split_on_char '\n' output)

type header_directories = (Path.t list, string) result Lazy.t

let header_directories t =
  lazy
    (match find t with
    | Error reason -> Error (reason ^ ", and it says where the headers of C are")
    | Ok () ->
        Result.bind (verbose_output t) (fun output ->
            match listed_directories output with
            | Some directories -> Ok (List.filter Fs.exists directories)
            | None ->
                Error
                  (Format.asprintf
                     "`%s -E -v` does not say where it looks for headers"
                     (name t))))
