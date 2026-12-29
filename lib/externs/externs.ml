module Diagnostic = Source.Diagnostic

type seen = Symbol.Set.t

type sources = {
  interface : seen;
  own : (Symbol.t * Source.Span.t) list;
  included : (Source.Span.t * seen) list;
}

let seen { interface; own; included } =
  let own = List.map (fun (symbol, _) -> symbol) own |> Symbol.Set.of_list in
  List.fold
    ~init:(Symbol.Set.union interface own)
    (fun all (_, seen) -> Symbol.Set.union all seen)
    included

(* What [s::Point] stands for in `module s : Shape = shape;` is not known here,
   and neither is the `Point` of a functor's parameter. *)
let stands_for_another id =
  match Symbol.Body_id.owner id with
  | Module _ | Parameter _ | Functor { path = _ :: _; _ } -> true
  | File | Module_type | Functor { path = []; _ } -> false

let same_body a b =
  Symbol.Body_id.equal a b || stands_for_another a || stands_for_another b

let can_agree (a : Interface.kind) (b : Interface.kind) =
  match (a, b) with
  | Function a, Function b -> Ty.signatures_can_agree ~same_body a b
  | Variable a, Variable b -> Ty.slots_can_agree ~same_body a b
  | (Function _ | Variable _ | Constant _ | Expression _), _ -> false

let kind (interface : Interface.t) symbol =
  Symbol.Map.find_opt symbol interface.values
  |> Option.map (fun (value : Interface.value) -> value.kind)

(* One with no type has been reported. *)
let differ interface a b =
  match (kind interface a, kind interface b) with
  | Some a, Some b -> not (can_agree a b)
  | None, _ | _, None -> false

(* Errors *)

let kind_texts a b =
  let text pp slot = Format.asprintf "%a" pp slot in
  let slot : Interface.kind -> Ty.slot = function
    | Function signature -> Ty.mutable_ (Function signature)
    | Variable slot | Expression { slot; _ } -> slot
    | Constant _ -> failwith "a constant is not declared `extern`"
  in
  let a = slot a and b = slot b in
  if String.equal (text Ty.pp_slot a) (text Ty.pp_slot b) then
    (text Ty.pp_qualified a, text Ty.pp_qualified b)
  else (text Ty.pp_slot a, text Ty.pp_slot b)

type found = { symbol : Symbol.t; at : Source.Span.t option }

let declares { symbol; _ } ty =
  Format.asprintf "`%s` declares it as `%s`"
    (Symbol.Module_id.name (Symbol.module_id symbol))
    ty

let are_of_one_module a b =
  Symbol.Module_id.equal (Symbol.module_id a.symbol) (Symbol.module_id b.symbol)

let different_types known ~earlier found =
  let message =
    Format.asprintf "`%s` is declared `extern` with different types"
      (Symbol.name found.symbol)
  in
  match (kind known earlier.symbol, kind known found.symbol) with
  | Some first, Some second -> (
      let first, second = kind_texts first second in
      let note = Diagnostic.Note (declares earlier first) in
      match (earlier.at, found.at) with
      | Some first_at, Some at when are_of_one_module earlier found ->
          let here = Format.asprintf "declared as `%s` here" in
          Diagnostic.error at ~label:(here second)
            ~related:[ (first_at, here first) ]
            message
      | _, Some at ->
          Diagnostic.error at ~label:(declares found second) ~notes:[ note ]
            message
      | _, None ->
          Diagnostic.file_error
            ~notes:[ note; Note (declares found second) ]
            message)
  | None, _ | _, None -> failwith "an `extern` declaration with no type"

(* The check *)

(* Those that are the same in C, in the order in which they are found: first in
   the interface, then in each include, and at last in the file itself. *)
let by_name { interface; own; included } =
  let add at (known, names) symbol =
    if Symbol.Set.mem symbol known then (known, names)
    else
      let found = { symbol; at } in
      let add_found earlier =
        Some (found :: Option.value ~default:[] earlier)
      in
      ( Symbol.Set.add symbol known,
        String.Map.update (Symbol.name symbol) add_found names )
  in
  let add_all at found seen =
    Symbol.Set.fold (fun symbol found -> add at found symbol) seen found
  in
  let found = add_all None (Symbol.Set.empty, String.Map.empty) interface in
  let found =
    List.fold ~init:found
      (fun found (at, seen) -> add_all (Some at) found seen)
      included
  in
  let _, names =
    List.sort
      (fun (_, (a : Source.Span.t)) (_, (b : Source.Span.t)) ->
        Int.compare a.start b.start)
      own
    |> List.fold ~init:found (fun found (symbol, at) ->
        add (Some at) found symbol)
  in
  String.Map.map List.rev names

let check ~known ~known_by_others ({ interface; included; _ } as sources) =
  let others = interface :: List.map (fun (_, seen) -> seen) included in
  let is_reported a b =
    differ known_by_others a b
    && List.exists
         (fun seen -> Symbol.Set.mem a seen && Symbol.Set.mem b seen)
         others
  in
  let conflict ({ symbol; _ } as found) earlier =
    earlier
    |> List.find_opt (fun { symbol = earlier; _ } ->
        differ known earlier symbol && not (is_reported earlier symbol))
    |> Option.map (fun earlier -> different_types known ~earlier found)
  in
  (* Many modules can declare one symbol, and only a few in different ways. So one
     of each type is kept. *)
  let has_type_of { symbol; _ } { symbol = earlier; _ } =
    kind known symbol = kind known earlier
  in
  let conflicts found =
    let add (earlier, errors) found =
      if List.exists (has_type_of found) earlier then (earlier, errors)
      else
        (earlier @ [ found ], Option.to_list (conflict found earlier) @ errors)
    in
    let _, errors = List.fold ~init:([], []) add found in
    List.rev errors
  in
  String.Map.bindings (by_name sources)
  |> List.concat_map (fun (_, found) -> conflicts found)
