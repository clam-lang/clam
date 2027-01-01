module Body_id = Symbol.Body_id

type 'members members = { found : 'members; needs : Body_id.t list }

type ('waiting, 'members) state =
  | Waiting of 'waiting
  | Being_read of 'waiting
  | Read of 'members members

type ('waiting, 'members) progress = {
  state : ('waiting, 'members) state;
  again : 'waiting option;  (** what it waits for once it is known *)
}

type ('waiting, 'members) t = {
  mutable progress : ('waiting, 'members) progress Body_id.Map.t;
      (** of those that are not known *)
}

type ('waiting, 'members) steps = {
  read_members : Body_id.t -> 'waiting -> 'members members option;
  settle : Body_id.t -> 'members -> unit;
  break_cycle : (Body_id.t * 'members) list -> Body_id.t * 'members members;
}

let create () = { progress = Body_id.Map.empty }
let find t id = Body_id.Map.find_opt id t.progress
let is_known t id = not (Body_id.Map.mem id t.progress)
let set t id progress = t.progress <- Body_id.Map.add id progress t.progress

let set_state t id state =
  let again = find t id |> Option.and_then (fun { again; _ } -> again) in
  set t id { state; again }

let wait t id waiting =
  match find t id with
  | Some ({ state = Being_read _ | Read _; _ } as progress) ->
      set t id { progress with again = Some waiting }
  | Some { state = Waiting _; _ } | None ->
      set t id { state = Waiting waiting; again = None }

let waiting t id =
  match find t id with
  | Some { state = Waiting waiting | Being_read waiting; _ } -> Some waiting
  | Some { state = Read _; _ } | None -> None

let members t id =
  match find t id with
  | Some { state = Read members; _ } -> Some members
  | Some { state = Waiting _ | Being_read _; _ } | None -> None

let replace_members t id members = set_state t id (Read members)

let now_known t id =
  match find t id with
  | Some { again = Some waiting; _ } ->
      set t id { state = Waiting waiting; again = None }
  | Some { again = None; _ } | None ->
      t.progress <- Body_id.Map.remove id t.progress

(* The place of a body among those that the walk has met. *)
type place = int

(* The earliest body of the walk that one can lead back to. *)
type leads_to =
  | Nothing_open  (** it is known now *)
  | Place of place
  | Further_out  (** a body that an outer walk is reading *)

let earliest a b =
  match (a, b) with
  | Further_out, _ | _, Further_out -> Further_out
  | Nothing_open, other | other, Nothing_open -> other
  | Place a, Place b -> Place (Int.min a b)

type 'members walk = {
  mutable places : place Body_id.Map.t;  (** of the bodies in [open_] *)
  mutable next : place;
  mutable open_ : (Body_id.t * 'members members) list;
      (** those that are read, and can lead back to one that is being walked
          through, the last one first *)
  mutable unreadable : Body_id.t option;
}

(* Takes the bodies from [id] on from those that are open. *)
let close_group walk id =
  let rec take group = function
    | ((other, _) as body) :: rest ->
        walk.places <- Body_id.Map.remove other walk.places;
        if Body_id.equal other id then (body :: group, rest)
        else take (body :: group) rest
    | [] -> failwith "a group without the body that it starts with"
  in
  let group, rest = take [] walk.open_ in
  walk.open_ <- rest;
  List.sort (fun (a, _) (b, _) -> Body_id.compare b a) group

(* A body whose group leads further out stays [Read]. A later walk goes through
   it again. *)
let read t { read_members; settle; break_cycle } ids =
  let walk =
    { places = Body_id.Map.empty; next = 0; open_ = []; unreadable = None }
  in
  let unreadable id =
    if Option.is_none walk.unreadable then walk.unreadable <- Some id;
    Further_out
  in
  let rec visit id =
    match (Body_id.Map.find_opt id walk.places, find t id) with
    | Some place, _ -> Place place
    | None, None -> Nothing_open
    | None, Some { state = Being_read _; _ } -> unreadable id
    | None, Some { state = Read members; _ } -> walk_through id members
    | None, Some { state = Waiting waiting; _ } -> (
        set_state t id (Being_read waiting);
        match read_members id waiting with
        | Some members ->
            set_state t id (Read members);
            walk_through id members
        | None ->
            set_state t id (Waiting waiting);
            unreadable id)
  and walk_through id ({ found = _; needs } as members) =
    let place = walk.next in
    walk.next <- place + 1;
    walk.places <- Body_id.Map.add id place walk.places;
    walk.open_ <- (id, members) :: walk.open_;
    let leads_to =
      List.fold ~init:(Place place)
        (fun leads_to needed -> earliest leads_to (visit needed))
        needs
    in
    match leads_to with
    | Place first when first = place ->
        known_after (close_group walk id);
        Nothing_open
    | Place _ | Further_out | Nothing_open -> leads_to
  (* Once one body of a group needs less, the walk starts again for the group,
     as the others may still need each other. *)
  and known_after = function
    | [ (id, { found; needs }) ] when not (List.exists (Body_id.equal id) needs)
      ->
        settle id found;
        now_known t id
    | group ->
        let id, members =
          break_cycle (List.map (fun (id, { found; _ }) -> (id, found)) group)
        in
        replace_members t id members;
        List.iter (fun (id, _) -> ignore (visit id)) group
  in
  List.iter (fun id -> ignore (visit id)) ids;
  walk.unreadable
