type t = {
  span : Source.Span.t;
  word : string;
  referent : Named.referent;
  role : Identity.role;
  moniker : Moniker.t;
  defined_by : Moniker.t option;
}

(* Whether the table of the root declares [referent], which makes it a local of
   a function: only [Resolve] notes where a symbol is declared so far. Once the
   declarations outside of functions are noted too, this has to ask something
   else, or every symbol of the root becomes a local. *)
let is_declared_in_root_table (analysis : Driver.analysis) :
    Named.referent -> bool = function
  | Symbol _ as symbol ->
      Option.is_some (Named.declaration (Lazy.force analysis.root.named) symbol)
  | Module _ | Functor _ | Module_type _ | Member _ -> false

(* Whether a name of the root at one of [places] stands for [referent]: the
   `compare` of [module type Ord { int compare(Key a, Key b); }], and not
   `elem::compare`, which is defined there too. [declared] has what each name of
   the root stands for, by where it starts. *)
let declared_at ~declared places referent =
  List.exists
    (fun ({ start; _ } : Identity.place) ->
      Source.Offset.Map.find_opt start declared
      |> Option.exists (Named.same referent))
    places

type found = { moniker : Moniker.t; defined_by : Moniker.t option }

(* The moniker of [referent], with [numbers] and [Local] numbers. *)
let monikers workspace analysis ~declared numbers referent =
  let local defined_by =
    let number, numbers = Local_numbers.number numbers referent in
    ({ moniker = Local number; defined_by }, numbers)
  in
  if is_declared_in_root_table analysis referent then local None
  else
    match Identity.of_referent workspace analysis referent with
    | Defined_at places ->
        ({ moniker = Global places; defined_by = None }, numbers)
    | Declared_only { in_module_type = []; _ } -> local None
    | Declared_only { in_module_type; _ }
      when declared_at ~declared in_module_type referent ->
        ({ moniker = Global in_module_type; defined_by = None }, numbers)
    | Declared_only { in_module_type; _ } ->
        local (Some (Moniker.Global in_module_type))

let in_file workspace path =
  match Workspace.analysis workspace path with
  | Ok analysis ->
      let names = Name.all analysis in
      let declared =
        List.fold_left
          (fun declared ({ name = { span; referent }; _ } : Name.spelled_name)
             -> Source.Offset.Map.add span.start referent declared)
          Source.Offset.Map.empty names
      in
      let occurrence numbers ({ word; name } : Name.spelled_name) =
        let { moniker; defined_by }, numbers =
          monikers workspace analysis ~declared numbers name.referent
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
