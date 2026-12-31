open Core

module Labels = Set.Make (struct
  type t = label

  let compare (Label a) (Label b) = Int.compare a b
end)

type t = Labels.t

let mem = Labels.mem

let rec add_block labels body = List.fold ~init:labels add body

and add labels ({ kind; span = _ } : stmt) =
  match kind with
  | Break label -> Labels.add label labels
  | Switch { value = _; cases; default } ->
      List.fold
        ~init:(Labels.add default labels)
        (fun labels (_, label) -> Labels.add label labels)
        cases
  | If { condition = _; then_; else_ } ->
      add_block (add_block labels then_) else_
  | Loop { label = _; body } | Labeled (_, body) | Block body ->
      add_block labels body
  | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Call _ | Fail _
  | Return _ ->
      labels

let in_body body = add_block Labels.empty body
