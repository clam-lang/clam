type progress = Unread of (unit -> unit) | Being_read | Read

type declaration = {
  declared : declared_symbol list;
  mutable progress : progress;
}

and declared_symbol = {
  waiting : declaration Queue.t;  (** the unread ones, in order *)
  mutable is_being_read : bool;
}

type t = { mutable by_symbol : declared_symbol Symbol.Map.t }
type found = Read | Needs_itself

let create () = { by_symbol = Symbol.Map.empty }

let declared_symbol t symbol =
  match Symbol.Map.find_opt symbol t.by_symbol with
  | Some declared -> declared
  | None ->
      let declared = { waiting = Queue.create (); is_being_read = false } in
      t.by_symbol <- Symbol.Map.add symbol declared t.by_symbol;
      declared

let wait t symbols read =
  let declared = List.map (declared_symbol t) symbols in
  let declaration = { declared; progress = Unread read } in
  List.iter (fun { waiting; _ } -> Queue.add declaration waiting) declared;
  declaration

(* A declaration leaves the queue of each of its symbols when it begins to be
   read, so the first in a queue is always unread, and each is taken once. *)
let rec read declaration =
  match declaration.progress with
  | Being_read | Read -> ()
  | Unread read_now ->
      declaration.progress <- Being_read;
      List.iter (read_before declaration) declaration.declared;
      let before =
        List.map
          (fun { is_being_read; _ } -> is_being_read)
          declaration.declared
      in
      let set declared is_being_read =
        declared.is_being_read <- is_being_read
      in
      List.iter (fun declared -> set declared true) declaration.declared;
      read_now ();
      List.iter2 set declaration.declared before;
      declaration.progress <- Read

(* Reads the declarations before [declaration], and takes it off the queue. *)
and read_before declaration ({ waiting; _ } as declared) =
  match Queue.peek_opt waiting with
  | Some earlier when earlier == declaration -> ignore (Queue.pop waiting)
  | Some earlier ->
      read earlier;
      read_before declaration declared
  | None -> ()

let rec read_waiting ({ waiting; _ } as declared) =
  match Queue.peek_opt waiting with
  | Some first ->
      read first;
      read_waiting declared
  | None -> ()

let read_all t symbol : found =
  match Symbol.Map.find_opt symbol t.by_symbol with
  | None -> Read
  | Some { is_being_read = true; _ } -> Needs_itself
  | Some declared ->
      read_waiting declared;
      Read
