type t = {
  span : Source.Span.t;
  word : string;
  referent : Named.referent;
  role : Identity.role;
  moniker : Moniker.t;
  defined_by : Moniker.t option;
}

(* Whether [referent] is a local of a function of the root: a symbol that the
   root declares in a function. *)
let is_local_of_function (analysis : Driver.analysis) : Named.referent -> bool =
  function
  | Symbol _ as symbol ->
      Named.places (Lazy.force analysis.root.named) symbol
      |> List.exists (fun ({ written_in; _ } : Named.place) ->
          match written_in with
          | In_function -> true
          | In_module | In_module_type -> false)
  | Module _ | Functor _ | Module_type _ | Member _ -> false

(* Whether the root declares [referent] at a place of [identity], which is in
   the braces of a module type: the `compare` of
   [module type Ord { int compare(Key a, Key b); }], and not `elem::compare`,
   which is defined there too, but which no name of the root declares. A place
   can be in another file. *)
let declared_in_root (analysis : Driver.analysis) ~root identity referent =
  Named.places (Lazy.force analysis.root.named) referent
  |> List.exists (fun ({ span; _ } : Named.place) ->
      Identity.is_defined_at identity { path = root; start = span.start })

(* What is known of a referent, which is the same for each of its names. *)
type found = {
  identity : Identity.t;
  moniker : Moniker.t;
  defined_by : Moniker.t option;
}

(* What is known of each referent that a name of the root stood for so far,
   and how many of them have a [Local] moniker. Each has its number in the
   order in which a name first stands for it. *)
type known = { found : found Named.Referent_map.t; locals : int }

(* [referent] with its identity and moniker, found now, and [known] with it. *)
let identify_referent workspace analysis ~root known referent =
  let identity = Identity.of_referent workspace analysis referent in
  let local defined_by =
    ( { identity; moniker = Local known.locals; defined_by },
      { known with locals = known.locals + 1 } )
  in
  let global places =
    ({ identity; moniker = Global places; defined_by = None }, known)
  in
  let found, known =
    if is_local_of_function analysis referent then local None
    else
      match identity with
      | Defined_at places -> global places
      | Declared_only { in_module_type = []; _ } -> local None
      | Declared_only { in_module_type; _ }
        when declared_in_root analysis ~root identity referent ->
          global in_module_type
      | Declared_only { in_module_type; _ } ->
          local (Some (Moniker.Global in_module_type))
  in
  ( found,
    { known with found = Named.Referent_map.add referent found known.found } )

let in_file workspace path =
  match Workspace.analysis workspace path with
  | Ok analysis ->
      let root = Workspace.canonical workspace path in
      let through_aliases = Identity.through_aliases workspace analysis in
      let occurrence known ({ word; name } : Name.spelled_name) =
        let referent = through_aliases name.referent in
        let { identity; moniker; defined_by }, known =
          match Named.Referent_map.find_opt referent known.found with
          | Some found -> (found, known)
          | None -> identify_referent workspace analysis ~root known referent
        in
        ( known,
          {
            span = name.span;
            word;
            referent = name.referent;
            role =
              Identity.role identity name.site
                ~at:{ path = root; start = name.span.start };
            moniker;
            defined_by;
          } )
      in
      snd
        (List.fold_left_map occurrence
           { found = Named.Referent_map.empty; locals = 0 }
           (Name.all analysis))
  | Error _ -> []
