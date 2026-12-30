type functor_ = { module_id : Module_id.t; start : int; name : string }

type identity =
  | File of Module_id.t
  | C_headers of Path.t list
  | Module of Instance_id.t

type argument = { identity : identity; name : string }
type t = { functor_ : functor_; arguments : argument list }

let compare_functors a b =
  match Module_id.compare a.module_id b.module_id with
  | 0 -> Int.compare a.start b.start
  | order -> order

let equal_functors a b = compare_functors a b = 0

let compare_identities a b =
  match (a, b) with
  | File a, File b -> Module_id.compare a b
  | C_headers a, C_headers b -> List.compare Path.compare a b
  | Module a, Module b -> Instance_id.compare a b
  | File _, (C_headers _ | Module _) | C_headers _, Module _ -> -1
  | C_headers _, File _ | Module _, (File _ | C_headers _) -> 1

let compare a b =
  match compare_functors a.functor_ b.functor_ with
  | 0 ->
      List.compare
        (fun a b -> compare_identities a.identity b.identity)
        a.arguments b.arguments
  | order -> order

let equal a b = compare a b = 0

module Set = Set.Make (struct
  type nonrec t = t

  let compare = compare
end)

let identity_text { identity; name } =
  match identity with
  | File module_id -> Format.asprintf "file %s" (Module_id.text module_id)
  | C_headers paths ->
      List.map Path.to_string paths
      |> String.concat "\n"
      |> Format.asprintf "headers %s"
  | Module instance ->
      Instance_id.module_id instance
      |> Module_id.text
      |> Format.asprintf "module %s in %s" name

let arguments_text { arguments; _ } =
  List.map identity_text arguments |> String.concat "\n"

let text { functor_; arguments } =
  Format.asprintf "%s(%s)" functor_.name
    (String.concat ", " (List.map (fun { name; _ } -> name) arguments))
