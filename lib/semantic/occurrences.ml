type t = {
  span : Source.Span.t;
  referent : Referent.t;
  role : Identity.role;
  moniker : Moniker.t;
}

let in_folder workspace ({ path; start } : Identity.place) : Moniker.place =
  { path = Workspace.path_in_folder workspace path; start }

let is_declared_in_function index : Referent.t -> bool = function
  | Symbol symbol ->
      Option.is_some (Check_index.declared_in_function index symbol)
  | Module _ | Functor _ | Module_type _ | Member _ -> false

(* The moniker of [referent], and [numbers] with it if it is a [Local]. *)
let moniker workspace analysis numbers referent =
  let local () =
    let number, numbers = Local_numbers.number numbers referent in
    (Moniker.Local number, numbers)
  in
  match Identity.of_referent workspace analysis referent with
  | Declared_only _ -> local ()
  | Defined_at _
    when is_declared_in_function (Workspace.index workspace analysis) referent
    ->
      local ()
  | Defined_at places ->
      (Moniker.Global (List.map (in_folder workspace) places), numbers)

let in_file workspace path =
  match Workspace.analysis workspace path with
  | Ok analysis ->
      let occurrence numbers (name : Name.t) =
        let moniker, numbers =
          moniker workspace analysis numbers name.referent
        in
        ( numbers,
          {
            span = name.span;
            referent = name.referent;
            role = Identity.role workspace analysis name;
            moniker;
          } )
      in
      Name.all analysis
      |> List.fold_left_map occurrence Local_numbers.empty
      |> snd
  | Error _ -> []
