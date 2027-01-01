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

(* What each name of the root stands for, by where it starts. The [path] of the
   root is the canonical one, as that of an [Identity.place] is. *)
type declared = {
  path : Path.t;
  referents : Named.referent Source.Offset.Map.t;
}

(* Whether a name of the root at one of [places] stands for [referent]: the
   `compare` of [module type Ord { int compare(Key a, Key b); }], and not
   `elem::compare`, which is defined there too. A place can be in another file,
   where the offset is that of another name. *)
let declared_at { path = root; referents } places referent =
  List.exists
    (fun ({ path; start } : Identity.place) ->
      Path.equal path root
      && Source.Offset.Map.find_opt start referents
         |> Option.exists (Named.same referent))
    places

type found = { moniker : Moniker.t; defined_by : Moniker.t option }

(* The moniker of [referent], with [numbers] and [Local] numbers. *)
let monikers workspace analysis declared numbers referent =
  let local defined_by =
    let number, numbers = Local_numbers.number numbers referent in
    ({ moniker = Local number; defined_by }, numbers)
  in
  if is_local_of_function analysis referent then local None
  else
    match Identity.of_referent workspace analysis referent with
    | Defined_at places ->
        ({ moniker = Global places; defined_by = None }, numbers)
    | Declared_only { in_module_type = []; _ } -> local None
    | Declared_only { in_module_type; _ }
      when declared_at declared in_module_type referent ->
        ({ moniker = Global in_module_type; defined_by = None }, numbers)
    | Declared_only { in_module_type; _ } ->
        local (Some (Moniker.Global in_module_type))

let in_file workspace path =
  match Workspace.analysis workspace path with
  | Ok analysis ->
      let names = Name.all analysis in
      let referents =
        List.fold_left
          (fun declared ({ name = { span; referent }; _ } : Name.spelled_name)
             -> Source.Offset.Map.add span.start referent declared)
          Source.Offset.Map.empty names
      in
      let declared = { path = Workspace.canonical workspace path; referents } in
      let occurrence numbers ({ word; name } : Name.spelled_name) =
        let { moniker; defined_by }, numbers =
          monikers workspace analysis declared numbers name.referent
        in
        ( numbers,
          {
            span = name.span;
            word;
            referent = name.referent;
            role = Identity.role workspace analysis name;
            moniker;
            defined_by;
          } )
      in
      snd (List.fold_left_map occurrence Local_numbers.empty names)
  | Error _ -> []
