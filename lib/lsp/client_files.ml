module Types = Linol.Lsp.Types

type open_file = { uri : Types.DocumentUri.t; text : string }

type t = {
  folders : Path.t list;
  open_files : open_file list;
  folder_at : Path.t Path.Map.t Lazy.t;
      (** the folders by their canonical paths *)
  uri_at : Types.DocumentUri.t Path.Map.t Lazy.t;
      (** the URIs of the open files by their canonical paths *)
}

let path_of_uri uri = Path.of_string (Types.DocumentUri.to_path uri)
let canonical path = Fs.canonicalize_file_opt path |> Option.value ~default:path
let canonical_path uri = canonical (path_of_uri uri)

(* Of two folders that are the same directory, the first. *)
let folders_by_canonical_path folders =
  List.fold_left
    (fun folder_at folder ->
      Path.Map.update (canonical folder)
        (fun earlier -> Some (Option.value earlier ~default:folder))
        folder_at)
    Path.Map.empty folders

(* Of two URIs of one file, the last, as [Semantic.Workspace] takes the text of
   the last. *)
let uris_by_canonical_path open_files =
  List.fold_left
    (fun uri_at ({ uri; _ } : open_file) ->
      Path.Map.add (canonical_path uri) uri uri_at)
    Path.Map.empty open_files

let make ~folders open_files =
  {
    folders;
    open_files;
    folder_at = lazy (folders_by_canonical_path folders);
    uri_at = lazy (uris_by_canonical_path open_files);
  }

let folders t = t.folders
let open_files t = t.open_files

(* The path to what is at [canonical] through the innermost folder that it is
   in. With `/home/me/link` at `/home/me/real`:

   {v
   /home/me/real/lib/a.clm   no folder, so the path of its directory, and a.clm
   /home/me/real/lib         no folder, so the path of its directory, and lib
   /home/me/real             /home/me/link
   v} *)
let rec path_through_folder folder_at canonical =
  match Path.Map.find_opt canonical folder_at with
  | Some folder -> Some folder
  | None -> (
      match (Path.parent canonical, Path.file_name canonical) with
      | Some directory, Some name ->
          path_through_folder folder_at directory
          |> Option.map (fun directory -> Path.(directory / name))
      | None, _ | _, None -> None)

let uri_of { folder_at; uri_at; _ } path =
  let path = canonical path in
  match Path.Map.find_opt path (Lazy.force uri_at) with
  | Some uri -> uri
  | None ->
      path_through_folder (Lazy.force folder_at) path
      |> Option.value ~default:path |> Path.to_string
      |> Types.DocumentUri.of_path
