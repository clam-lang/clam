type place = { path : Path.t; start : Source.Offset.t }

type t =
  | Defined_at of place list
  | Declared_only of { referent : Named.referent; in_module_type : place list }

(* Whether the name at [target] declares something in the braces of a module
   type, as the table of its file says. *)
let in_module_type ({ span; written_in; _ } : Definition.target) =
  match written_in with
  | Clam file ->
      Named.at (Lazy.force file.named) span.start
      |> List.exists (fun ({ site; _ } : Named.name) ->
          match site with
          | Declares_here In_module_type -> true
          | Declares_here (In_function | In_module) | Uses_here -> false)
  | C_header -> false

let place_of workspace ({ path; span; _ } : Definition.target) =
  { path = Workspace.canonical workspace path; start = span.start }

let through_aliases workspace (analysis : Driver.analysis) :
    Named.referent -> Named.referent =
  let instances = Check_index.instances (Workspace.index workspace analysis) in
  let followed find value =
    Option.value (find instances value) ~default:value
  in
  function
  | Symbol symbol -> Symbol (followed Instances.symbol_in_alias_target symbol)
  | Module { name; module_ } ->
      Module
        {
          name;
          module_ =
            followed Instances.module_in_alias_target
              (Modules.aliased ~loaded:analysis.loaded module_);
        }
  | Functor functor_ ->
      Functor (followed Instances.functor_in_alias_target functor_)
  | (Module_type _ | Member _) as referent -> referent

let of_referent workspace analysis referent =
  let referent = through_aliases workspace analysis referent in
  match Definition.of_referent Definition workspace analysis referent with
  | targets when List.exists in_module_type targets ->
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

let is_defined_at identity place =
  let places =
    match identity with
    | Defined_at places -> places
    | Declared_only { in_module_type; _ } -> in_module_type
  in
  List.exists (same_place place) places

type role = Defines | Declares | Uses

let role identity (site : Named.site) ~at =
  match site with
  | Uses_here -> Uses
  | Declares_here (_ : Named.written_in) ->
      if is_defined_at identity at then Defines else Declares
