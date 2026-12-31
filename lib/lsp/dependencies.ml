module Uri = Linol.Lsp.Types.DocumentUri
module Uris = Set.Make (Uri)
module Uri_map = Map.Make (Uri)

type t = {
  reads : Document.files_read Uri_map.t;  (** the edges, from each open file *)
  readers : Uris.t Path.Map.t;  (** the same edges, to each file read *)
  read_any : Uris.t;  (** those whose check failed *)
}

let empty =
  { reads = Uri_map.empty; readers = Path.Map.empty; read_any = Uris.empty }

let update_readers uri edit files readers =
  let edit_one path readers =
    Path.Map.update path
      (fun uris ->
        let uris = edit uri (Option.value uris ~default:Uris.empty) in
        if Uris.is_empty uris then None else Some uris)
      readers
  in
  Path.Set.fold edit_one files readers

let forget t uri =
  match Uri_map.find_opt uri t.reads with
  | None -> t
  | Some (Only files) ->
      {
        t with
        reads = Uri_map.remove uri t.reads;
        readers = update_readers uri Uris.remove files t.readers;
      }
  | Some Any ->
      {
        t with
        reads = Uri_map.remove uri t.reads;
        read_any = Uris.remove uri t.read_any;
      }

let record t uri (files_read : Document.files_read) =
  let t = forget t uri in
  let t = { t with reads = Uri_map.add uri files_read t.reads } in
  match files_read with
  | Only files ->
      { t with readers = update_readers uri Uris.add files t.readers }
  | Any -> { t with read_any = Uris.add uri t.read_any }

let readers t path =
  Path.Map.find_opt path t.readers
  |> Option.value ~default:Uris.empty
  |> Uris.union t.read_any |> Uris.elements
