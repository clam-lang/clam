type functor_ = {
  module_id : Module_id.t;
  origin : Origin.t;
  start : int;
  name : string;
}

type identity =
  | File of Module_id.t
  | C_headers of Header_id.t list
  | Module of Instance_id.t
  | Parameter of Instance_id.t

type t = { functor_ : functor_; arguments : argument list }
and argument = { identity : identity; inside : segment list }
and segment = Name of string | Applied of t

let compare_functors a b =
  match Module_id.compare a.module_id b.module_id with
  | 0 -> (
      match Stdlib.compare a.origin b.origin with
      | 0 -> Int.compare a.start b.start
      | order -> order)
  | order -> order

let equal_functors a b = compare_functors a b = 0

module Functor_map = Map.Make (struct
  type t = functor_

  let compare = compare_functors
end)

let compare_identities a b =
  match (a, b) with
  | File a, File b -> Module_id.compare a b
  | C_headers a, C_headers b -> List.compare Header_id.compare a b
  | Module a, Module b | Parameter a, Parameter b -> Instance_id.compare a b
  | File _, (C_headers _ | Module _ | Parameter _)
  | C_headers _, (Module _ | Parameter _)
  | Module _, Parameter _ ->
      -1
  | C_headers _, File _
  | Module _, (File _ | C_headers _)
  | Parameter _, (File _ | C_headers _ | Module _) ->
      1

let compare a b =
  match compare_functors a.functor_ b.functor_ with
  | 0 ->
      List.compare
        (fun a b -> compare_identities a.identity b.identity)
        a.arguments b.arguments
  | order -> order

let equal a b = compare a b = 0

module Ordered = struct
  type nonrec t = t

  let compare = compare
end

module Set = Set.Make (Ordered)
module Map = Map.Make (Ordered)

let is_in_functor { arguments; _ } =
  List.exists
    (fun { identity; _ } ->
      match identity with
      | Parameter _ -> true
      | File _ | C_headers _ | Module _ -> false)
    arguments

let map_arguments f t = { t with arguments = List.map f t.arguments }

let files_of { identity; _ } =
  match identity with
  | File module_id -> [ Named_file.Module module_id ]
  | Module instance -> [ Module (Instance_id.module_id instance) ]
  | Parameter _ -> []
  | C_headers headers ->
      List.map (fun header -> Named_file.Header header) headers

let rec text ~file_name { functor_; arguments } =
  Format.asprintf "%s(%s)" functor_.name
    (List.map (argument_text ~file_name) arguments |> String.concat ", ")

and argument_text ~file_name ({ inside; _ } as argument) =
  let inside = List.map (segment_text ~file_name) inside in
  match files_of argument with
  | [] -> String.concat "::" inside
  | files ->
      (List.map file_name files |> String.concat ", ") :: inside
      |> String.concat "::"

and segment_text ~file_name = function
  | Name name -> name
  | Applied application -> text ~file_name application

let rec named_files segments =
  let in_argument ({ inside; _ } as argument) =
    files_of argument @ named_files inside
  in
  List.concat_map
    (function
      | Name _ -> []
      | Applied { arguments; _ } -> List.concat_map in_argument arguments)
    segments

let identity_text ({ identity; _ } as argument) =
  match identity with
  | File module_id -> Format.asprintf "file %s" (Module_id.text module_id)
  | C_headers headers ->
      List.map Header_id.text headers
      |> String.concat "\n"
      |> Format.asprintf "headers %s"
  | Module instance | Parameter instance ->
      Instance_id.module_id instance
      |> Module_id.text
      |> Format.asprintf "module %s in %s"
           (argument_text ~file_name:Named_file.name argument)

let arguments_text { arguments; _ } =
  List.map identity_text arguments |> String.concat "\n"
