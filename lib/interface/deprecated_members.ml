type t = Attributes.mark option iarray Body_marks.t

let empty = Body_marks.empty
let union = Body_marks.union

let add id marks t =
  if List.exists Option.is_some marks then
    Body_marks.add id (Iarray.of_list marks) t
  else t

let find ({ body_id; index } : Named.member) t =
  Body_marks.find body_id t
  |> Option.and_then (fun marks -> Iarray.get marks index)

let instantiate = Body_marks.instantiate
let filter = Body_marks.filter
