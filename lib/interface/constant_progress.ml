type declaration_progress =
  | Unread of (unit -> Ty.slot list)
  | Being_read
  | Read of Ty.slot array

type declaration = { mutable progress : declaration_progress }

let read_slots declaration =
  match declaration.progress with
  | Read slots -> Some slots
  | Being_read -> None
  | Unread read ->
      declaration.progress <- Being_read;
      let slots = Array.of_list (read ()) in
      declaration.progress <- Read slots;
      Some slots

let declared_type declaration ~position =
  read_slots declaration |> Option.map (fun slots -> slots.(position))

type waiting = {
  scope : Modules.t;
  declaration : declaration;
  position : int;
  initializer_ : Ast.expr;
  name : Source.Span.t;
}

type progress =
  | Waiting of waiting
  | Being_evaluated of { name : Source.Span.t }
  | Evaluated of Interface_intf.Types.constant option

type t = {
  mutable progress : progress Symbol.Map.t;
  mutable declared : Symbol.t list;  (** the last one first *)
  mutable declarations : declaration list;
}

let create () =
  { progress = Symbol.Map.empty; declared = []; declarations = [] }

let declaration t read =
  let declaration = { progress = Unread read } in
  t.declarations <- declaration :: t.declarations;
  declaration

let read_types t =
  List.iter (fun declaration -> ignore (read_slots declaration)) t.declarations

let wait t symbol waiting =
  t.progress <- Symbol.Map.add symbol (Waiting waiting) t.progress;
  t.declared <- symbol :: t.declared

let find t symbol = Symbol.Map.find_opt symbol t.progress

let set t symbol progress =
  t.progress <- Symbol.Map.add symbol progress t.progress

let declared t = List.rev t.declared
