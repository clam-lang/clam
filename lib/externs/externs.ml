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
  | Module _ | Parameter _
  | Functor { declared = By_module_type; _ }
  | Application { declared = By_module_type; _ } ->
      true
  | In_file _ | Module_type
  | Functor { declared = By_body; _ }
  | Application { declared = By_body; _ } ->
      false

let same_body a b =
  Symbol.Body_id.equal a b || stands_for_another a || stands_for_another b

let equal (a : Interface.kind) (b : Interface.kind) =
  match (a, b) with
  | Function a, Function b ->
      a.returns = b.returns && Ty.equal_signatures a.signature b.signature
  | Variable a, Variable b -> Ty.equal_slots a b
  | (Function _ | Variable _ | Constant _ | Expression _), _ -> false

let types_can_agree (a : Interface.kind) (b : Interface.kind) =
  match (a, b) with
  | Function a, Function b ->
      Ty.signatures_can_agree ~same_body a.signature b.signature
  | Variable a, Variable b -> Ty.slots_can_agree ~same_body a b
  | (Function _ | Variable _ | Constant _ | Expression _), _ -> false

let same_returns (a : Interface.kind) (b : Interface.kind) =
  match (a, b) with
  | Function a, Function b -> a.returns = b.returns
  | (Function _ | Variable _ | Constant _ | Expression _), _ -> true

let can_agree a b = types_can_agree a b && same_returns a b

let kind (interface : Interface.t) symbol =
  Symbol.Map.find_opt symbol interface.values
  |> Option.map (fun (value : Interface.value) -> value.kind)

(* One with no type has been reported. *)
let differ interface a b =
  match (kind interface a, kind interface b) with
  | Some a, Some b -> not (can_agree a b)
  | None, _ | _, None -> false

(* Errors *)

(* The text of a function has its attribute only if the other has none. *)
let kind_texts a b =
  let attribute ~(other : Interface.kind) (kind : Interface.kind) =
    match (kind, other) with
    | Function { returns = Never_returns; _ }, Function { returns = Returns; _ }
      ->
        "[[noreturn]] "
    | (Function _ | Variable _ | Constant _ | Expression _), _ -> ""
  in
  let slot : Interface.kind -> Ty.slot = function
    | Function { signature; _ } -> Ty.mutable_ (Function signature)
    | Variable slot | Expression { slot; _ } -> slot
    | Constant _ -> failwith "a constant is not declared `extern`"
  in
  let first, second = Ty.distinguishing_texts (slot a) (slot b) in
  (attribute a ~other:b ^ first, attribute b ~other:a ^ second)

let declares module_ ty = Format.asprintf "`%s` declares it as `%s`" module_ ty

let different_types ?note known ~earlier ~at symbol =
  match (kind known earlier, kind known symbol) with
  | Some first, Some second -> (
      let message =
        Format.asprintf "`%s` is declared `extern` %s" (Symbol.name symbol)
          (if types_can_agree first second && not (same_returns first second)
           then "with and without `noreturn`"
           else "with different types")
      in
      let first, second = kind_texts first second in
      let file symbol = Symbol.Named_file.Module (Symbol.module_id symbol) in
      let file_name =
        Symbol.Named_file.distinguishing_names [ file earlier; file symbol ]
      in
      let module_of symbol =
        file_name (file symbol) :: Symbol.Owner.path (Symbol.owner symbol)
        |> String.concat "::"
      in
      let earlier = declares (module_of earlier) first in
      let label = declares (module_of symbol) second in
      let notes texts =
        List.map (fun text -> Diagnostic.Note text) (texts @ Option.to_list note)
      in
      match at with
      | Some at -> Diagnostic.error at ~label ~notes:(notes [ earlier ]) message
      | None -> Diagnostic.file_error ~notes:(notes [ earlier; label ]) message)
  | None, _ | _, None -> failwith "an `extern` declaration with no type"

(* The check *)

type found = { symbol : Symbol.t; at : Source.Span.t option }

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
    List.fold ~init:found
      (fun found (symbol, at) -> add (Some at) found symbol)
      own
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
  let conflict { symbol; at } earlier =
    earlier
    |> List.find_opt (fun { symbol = earlier; _ } ->
        differ known earlier symbol && not (is_reported earlier symbol))
    |> Option.map (fun { symbol = earlier; _ } ->
        different_types known ~earlier ~at symbol)
  in
  (* Many modules can declare one symbol, and only a few in different ways. So one
     of each type is kept. *)
  let has_type_of { symbol; _ } { symbol = earlier; _ } =
    match (kind known symbol, kind known earlier) with
    | Some a, Some b -> equal a b
    | None, None -> true
    | Some _, None | None, Some _ -> false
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

let check_used ~known ~differ sources names =
  let conflict name =
    let differs_from_an_earlier found =
      let rec from earlier = function
        | [] -> None
        | { symbol; at } :: rest -> (
            match List.find_opt (fun first -> differ first symbol) earlier with
            | Some first -> Some (first, symbol, at)
            | None -> from (earlier @ [ symbol ]) rest)
      in
      from [] found
    in
    String.Map.find_opt name (by_name sources)
    |> Option.and_then differs_from_an_earlier
    |> Option.map (fun (earlier, symbol, at) ->
        different_types known ~earlier ~at symbol
          ~note:"they differ also where the abstract types are known")
  in
  List.filter_map conflict names
