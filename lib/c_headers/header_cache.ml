type key = { configuration : Header_parse.configuration; headers : C_include.t }

module Keys = Map.Make (struct
  type t = key

  let compare = Stdlib.compare
end)

type 'found node = { mutable next : 'found step Keys.t }

and 'found step = {
  found : 'found;
  stamps : (Path.t * Fs.Stamp.t option) list;  (** of the files read *)
  after : 'found node;
}

type 'found t = { mutable starts : 'found node Path.Map.t }

let create () = { starts = Path.Map.empty }

type 'found position = At of 'found node | Not_remembered

let start cache ~project_root =
  match cache with
  | None -> Not_remembered
  | Some cache -> (
      match Path.Map.find_opt project_root cache.starts with
      | Some node -> At node
      | None ->
          let node = { next = Keys.empty } in
          cache.starts <- Path.Map.add project_root node cache.starts;
          At node)

type 'found reading = { found : 'found; files : Path.t list }

let stamp path = (path, Fs.Stamp.of_file path)

let unchanged step =
  List.for_all
    (fun (path, stamp) ->
      Option.equal Fs.Stamp.equal (Fs.Stamp.of_file path) stamp)
    step.stamps

let remember node key { found; files } =
  let step =
    { found; stamps = List.map stamp files; after = { next = Keys.empty } }
  in
  node.next <- Keys.add key step node.next;
  (found, At step.after)

let read position key ~keep read =
  match position with
  | Not_remembered -> ((read ()).found, Not_remembered)
  | At node -> (
      match Keys.find_opt key node.next with
      | Some step when unchanged step -> (step.found, At step.after)
      | Some _ | None ->
          let reading = read () in
          if keep reading.found then remember node key reading
          else (reading.found, Not_remembered))
