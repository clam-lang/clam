module Uri = Linol.Lsp.Types.DocumentUri

type urgency = Waited_for | Edited_last | Other

let rank = function Waited_for -> 0 | Edited_last -> 1 | Other -> 2

let sort ~waited_for ~last_edited uris =
  let urgency uri =
    if waited_for uri then Waited_for
    else if Option.equal Uri.equal last_edited (Some uri) then Edited_last
    else Other
  in
  let compare a b =
    match Int.compare (rank (urgency a)) (rank (urgency b)) with
    | 0 -> Uri.compare a b
    | order -> order
  in
  List.sort compare uris
