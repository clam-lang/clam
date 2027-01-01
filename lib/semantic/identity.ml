type place = { path : Path.t; start : Source.Offset.t }

type t =
  | Defined_at of place list
  | Declared_only of { referent : Named.referent; in_module_type : place list }

(* Whether the name at [target] declares something in the braces of a module
   type. The table of its file says so for a symbol and a member. A module, a
   functor and a module type are not noted there so far, so for those the
   braces around the place are looked for in the syntax. *)
let in_module_type workspace analysis
    ({ span; written_in; _ } : Definition.target) =
  match written_in with
  | Clam file -> (
      match Named.at (Lazy.force file.named) span.start with
      | Some { site = Declares_here In_module_type; _ } -> true
      | Some { site = Declares_here (In_function | In_module) | Uses_here; _ }
        ->
          false
      | None ->
          Check_index.in_module_type
            (Workspace.index workspace analysis)
            file span.start)
  | C_header -> false

let place_of workspace ({ path; span; _ } : Definition.target) =
  { path = Workspace.canonical workspace path; start = span.start }

let of_referent workspace analysis referent =
  match Definition.of_referent Definition workspace analysis referent with
  | targets when List.exists (in_module_type workspace analysis) targets ->
      Declared_only
        { referent; in_module_type = List.map (place_of workspace) targets }
  | [] -> Declared_only { referent; in_module_type = [] }
  | targets -> Defined_at (List.map (place_of workspace) targets)

let same_place a b =
  Path.equal a.path b.path && Source.Offset.equal a.start b.start

let same a b =
  match (a, b) with
  | Defined_at a, Defined_at b -> List.equal same_place a b
  | Declared_only a, Declared_only b -> Named.same a.referent b.referent
  | (Defined_at _ | Declared_only _), _ -> false

type role = Defines | Declares | Uses

let role workspace (analysis : Driver.analysis) ({ span; referent } : Name.t) =
  let root = Workspace.canonical workspace analysis.root.path in
  let is_here ({ path; span = place; _ } : Definition.target) =
    Path.equal (Workspace.canonical workspace path) root
    && Source.Offset.equal place.start span.start
  in
  let found_here goal =
    Definition.of_referent goal workspace analysis referent
    |> List.exists is_here
  in
  if found_here Definition then Defines
  else if found_here Declaration then Declares
  else Uses
