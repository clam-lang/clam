type file_references = {
  path : Path.t;
  text : string;
  names : Source.Span.t list;
}

(* Whether [text] has [word] in it, also inside a longer word. It costs the
   length of [text] times that of [word], which is that of a name. *)
let contains ~word text =
  let last = String.length text - String.length word in
  let rec from start =
    start <= last
    && (String.equal (String.sub text start (String.length word)) word
       || from (start + 1))
  in
  from 0

(* The name that the references are of: the identity of each thing that it
   stands for, which is one but for a name of a `using`, and how it is
   spelled. *)
type wanted = { identities : Identity.t list; word : string }

let wanted workspace (analysis : Driver.analysis) offset =
  match (Name.at analysis offset, Name.word_at analysis offset) with
  | (_ :: _ as names), Some word ->
      Some
        {
          identities =
            List.map
              (fun ({ referent; _ } : Name.t) ->
                Identity.of_referent workspace analysis referent)
              names;
          word;
        }
  | [], _ | _ :: _, None -> None

(* The names in the root of [analysis] that are spelled as [wanted] is and are
   one of the things that it stands for, and whose role [keep] is true for. The
   identity of each referent is found once, for its first name. A name that
   stands for several of them is there once: its names are next to each other
   in [Name.spelled]. *)
let same_names workspace { identities; word } ~keep (analysis : Driver.analysis)
    =
  let root = Workspace.canonical workspace analysis.root.path in
  let add_if_same (known, spans) ({ span; referent; site; _ } : Name.t) =
    let identity_of_name, known =
      match Named.Referent_map.find_opt referent known with
      | Some identity_of_name -> (identity_of_name, known)
      | None ->
          let identity_of_name =
            Identity.of_referent workspace analysis referent
          in
          ( identity_of_name,
            Named.Referent_map.add referent identity_of_name known )
    in
    let role =
      Identity.role identity_of_name site
        ~at:{ path = root; start = span.start }
    in
    let is_last =
      match spans with last :: _ -> Source.Span.equal last span | [] -> false
    in
    if
      List.exists (Identity.same identity_of_name) identities
      && keep role && not is_last
    then (known, span :: spans)
    else (known, spans)
  in
  Name.spelled analysis word
  |> List.fold_left add_if_same (Named.Referent_map.empty, [])
  |> snd |> List.rev

let in_file workspace path offset =
  match Workspace.analysis workspace path with
  | Ok analysis -> (
      match wanted workspace analysis offset with
      | Some wanted ->
          same_names workspace wanted
            ~keep:(fun (_ : Identity.role) -> true)
            analysis
      | None -> [])
  | Error _ -> []

let in_workspace workspace ~include_declaration path offset =
  match Workspace.analysis workspace path with
  | Ok analysis -> (
      match wanted workspace analysis offset with
      | Some wanted ->
          let keep : Identity.role -> bool = function
            | Defines | Declares -> include_declaration
            | Uses -> true
          in
          let in_analysis path (analysis : Driver.analysis) =
            {
              path;
              text = analysis.root.text;
              names = same_names workspace wanted ~keep analysis;
            }
          in
          let own_path = Workspace.canonical workspace path in
          let other ({ path; text } : Workspace.open_file) =
            if
              Path.equal (Workspace.canonical workspace path) own_path
              || not (contains ~word:wanted.word text)
            then None
            else
              Workspace.analysis workspace path
              |> Result.to_option
              |> Option.map (in_analysis path)
          in
          in_analysis path analysis
          :: List.filter_map other (Workspace.module_files workspace)
          |> List.filter (fun ({ names; _ } : file_references) ->
              not (List.is_empty names))
      | None -> [])
  | Error _ -> []
