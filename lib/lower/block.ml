open State

(* Whether anything in [body], however deep, goes to [label]. *)
let rec breaks label body = List.exists (stmt_breaks label) body

and stmt_breaks label ({ kind; _ } : Core.stmt) =
  match kind with
  | Break target -> target = label
  | Switch { cases; default; _ } ->
      default = label || List.exists (fun (_, target) -> target = label) cases
  | If { then_; else_; _ } -> breaks label then_ || breaks label else_
  | Loop { body; _ } | Labeled (_, body) | Block body -> breaks label body
  | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Call _ | Fail _
  | Return _ ->
      false

let labeled_if_left st label body =
  if breaks label body then [ made st (Labeled (label, body)) ] else body

(* Whether something can point to it. *)
let lasts ({ kind; _ } : Core.local) =
  match kind with Variable _ -> true | Temporary -> false

(* Whether a variable is declared in [body] itself. A [Labeled] is looked into,
   as it does not end the variables in it: the C that is written for one has no
   braces. An `if`, a loop and a [Block] do end theirs. *)
let rec declares body = List.exists stmt_declares body

and stmt_declares ({ kind; _ } : Core.stmt) =
  match kind with
  | Declare (local, _)
  | Read_volatile (local, _)
  | Call { result = Some local; _ } ->
      lasts local
  | Labeled (_, body) -> declares body
  | Call { result = None; _ }
  | Assign _ | Write_volatile _ | If _ | Loop _ | Break _ | Switch _ | Fail _
  | Block _ | Return _ ->
      false

let unwrap_last_block body : Core.stmt list =
  match List.rev body with
  | { Core.kind = Block last; _ } :: before -> List.rev_append before last
  | _ -> body

let block_if_declares st body =
  let body = unwrap_last_block body in
  if declares body then [ made st (Block body) ] else body

let leaving st label body : Core.stmt list =
  match List.rev body with
  | { Core.kind = Break _ | Return _; _ } :: _ -> body
  | _ -> body @ [ made st (Break label) ]

let or_fail st failed search failure ~at : Core.stmt list =
  [
    made st (Labeled (failed, [ made st search ]));
    made st (Fail { failure; at = position st at });
  ]
