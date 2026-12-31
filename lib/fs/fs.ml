let working_directory () = Path.of_string (Sys.getcwd ())
let change_directory path = Sys.chdir (Path.to_string path)

let in_directory path f =
  let previous = working_directory () in
  change_directory path;
  Fun.protect ~finally:(fun () -> change_directory previous) f

let exists path = Sys.file_exists (Path.to_string path)
let canonicalize path = Path.to_string path |> Unix.realpath |> Path.of_string

let canonicalize_file path =
  match canonicalize path with
  | path -> path
  | exception (Unix.Unix_error (ENOENT, _, _) as missing) -> (
      match (Path.parent path, Path.file_name path) with
      | Some directory, Some name -> Path.(canonicalize directory / name)
      | None, _ | _, None -> raise missing)

let canonicalize_file_opt path =
  match canonicalize_file path with
  | path -> Some path
  | exception Unix.Unix_error _ -> None

let is_executable path =
  let path = Path.to_string path in
  match Unix.access path [ X_OK ] with
  | () -> not (Sys.is_directory path)
  | exception Unix.Unix_error _ -> false

let read path =
  In_channel.with_open_bin (Path.to_string path) In_channel.input_all

let write path text =
  Out_channel.with_open_bin (Path.to_string path) (fun channel ->
      Out_channel.output_string channel text)

let remove path = Sys.remove (Path.to_string path)

let symlink ~target path =
  Unix.symlink (Path.to_string target) (Path.to_string path)

(* [lstat], so that a link to a directory is removed as a link. *)
let rec remove_all path =
  let name = Path.to_string path in
  match (Unix.lstat name).st_kind with
  | S_DIR ->
      Sys.readdir name
      |> Array.iter (fun entry -> remove_all Path.(path / entry));
      Sys.rmdir name
  | S_REG | S_LNK | S_CHR | S_BLK | S_FIFO | S_SOCK -> Sys.remove name

let rec files_under ~skip directory =
  let entry name =
    let path = Path.(directory / name) in
    match (Unix.lstat (Path.to_string path)).st_kind with
    | S_DIR -> if skip name then [] else files_under ~skip path
    | S_REG -> [ path ]
    | S_LNK -> (
        match (Unix.stat (Path.to_string path)).st_kind with
        | S_REG -> [ path ]
        | S_DIR | S_LNK | S_CHR | S_BLK | S_FIFO | S_SOCK -> []
        | exception Unix.Unix_error _ -> [])
    | S_CHR | S_BLK | S_FIFO | S_SOCK -> []
    | exception Unix.Unix_error _ -> []
  in
  match Sys.readdir (Path.to_string directory) with
  | entries ->
      Array.sort String.compare entries;
      List.concat_map entry (Array.to_list entries)
  | exception Sys_error _ -> []

let with_temporary_directory ~prefix f =
  let directory = canonicalize (Path.of_string (Filename.temp_dir prefix "")) in
  Fun.protect ~finally:(fun () -> remove_all directory) (fun () -> f directory)

let replace path text =
  let target = Path.to_string (canonicalize path) in
  Unix.access target [ W_OK ];
  let temporary, channel =
    Filename.open_temp_file ~mode:[ Open_binary ]
      ~temp_dir:(Filename.dirname target)
      ("." ^ Filename.basename target)
      ".tmp"
  in
  match
    Fun.protect
      ~finally:(fun () -> Out_channel.close_noerr channel)
      (fun () ->
        Out_channel.output_string channel text;
        Out_channel.close channel);
    Unix.chmod temporary (Unix.stat target).st_perm;
    Sys.rename temporary target
  with
  | () -> ()
  | exception error ->
      Sys.remove temporary;
      raise error

let rec make_directory path =
  if not (exists path) then (
    Option.iter make_directory (Path.parent path);
    try Sys.mkdir (Path.to_string path) 0o777
    with Sys_error _ when exists path -> ())

let write_if_changed path text =
  let is_there =
    match read path with
    | found -> String.equal found text
    | exception Sys_error _ -> false
  in
  if not is_there then write path text

module Stamp = struct
  type t = { changed : float; size : int; inode : int }

  let of_file path =
    match Unix.stat (Path.to_string path) with
    | { st_mtime; st_size; st_ino; _ } ->
        Some { changed = st_mtime; size = st_size; inode = st_ino }
    | exception Unix.Unix_error ((ENOENT | ENOTDIR), _, _) -> None

  let equal a b =
    Float.equal a.changed b.changed && a.size = b.size && a.inode = b.inode
end
