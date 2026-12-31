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

(* The name that the references are of: its identity, and how it is spelled. *)
type wanted = { identity : Identity.t; word : string }

let wanted workspace (analysis : Driver.analysis) offset =
  match (Name.at analysis offset, Name.word_at analysis offset) with
  | Some named, Some word ->
      Some
        {
          identity = Identity.of_referent workspace analysis named.referent;
          word;
        }
  | Some _, None | None, _ -> None

(* The names in the root of [analysis] that are spelled as [wanted] is and are
   the same thing, and that [keep] is true for. *)
let same_names workspace { identity; word } ~keep (analysis : Driver.analysis) =
  Name.spelled analysis word
  |> List.filter (fun (named : Name.t) ->
      Identity.same identity
        (Identity.of_referent workspace analysis named.referent)
      && keep named)
  |> List.map (fun ({ span; _ } : Name.t) -> span)

let in_file workspace path offset =
  match Workspace.analysis workspace path with
  | Ok analysis -> (
      match wanted workspace analysis offset with
      | Some wanted ->
          same_names workspace wanted ~keep:(fun _ -> true) analysis
      | None -> [])
  | Error _ -> []

let in_workspace workspace ~include_declaration path offset =
  match Workspace.analysis workspace path with
  | Ok analysis -> (
      match wanted workspace analysis offset with
      | Some wanted ->
          let keep (analysis : Driver.analysis) named =
            include_declaration
            ||
            match Identity.role workspace analysis named with
            | Defines | Declares -> false
            | Uses -> true
          in
          let in_analysis path (analysis : Driver.analysis) =
            {
              path;
              text = analysis.root.text;
              names = same_names workspace wanted ~keep:(keep analysis) analysis;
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
