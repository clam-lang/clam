type place = { path : Path.t; start : Source.Offset.t }

type t =
  | Defined_at of place list
  | Declared_only of Referent.t
      (** defined in a module type, or nowhere that a search found *)

let in_module_type workspace analysis
    ({ span; written_in; _ } : Definition.target) =
  match written_in with
  | Clam file ->
      Check_index.in_module_type
        (Workspace.index workspace analysis)
        file span.start
  | C_header -> false

let of_referent workspace analysis referent =
  match Definition.of_referent Definition workspace analysis referent with
  | [] -> Declared_only referent
  | targets when List.exists (in_module_type workspace analysis) targets ->
      Declared_only referent
  | targets ->
      Defined_at
        (List.map
           (fun ({ path; span; _ } : Definition.target) ->
             { path = Workspace.canonical workspace path; start = span.start })
           targets)

let same_place a b =
  Path.equal a.path b.path && Source.Offset.equal a.start b.start

let same a b =
  match (a, b) with
  | Defined_at a, Defined_at b -> List.equal same_place a b
  | Declared_only a, Declared_only b -> Referent.same a b
  | (Defined_at _ | Declared_only _), _ -> false

let is_declaration workspace (analysis : Driver.analysis)
    ({ span; referent } : Name.t) =
  let root = Workspace.canonical workspace analysis.root.path in
  let is_here ({ path; span = place; _ } : Definition.target) =
    Path.equal (Workspace.canonical workspace path) root
    && Source.Offset.equal place.start span.start
  in
  List.exists
    (fun goal ->
      Definition.of_referent goal workspace analysis referent
      |> List.exists is_here)
    [ Definition.Declaration; Definition ]
