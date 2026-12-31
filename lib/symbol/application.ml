type functor_place =
  | Written_at of { origin : Origin.t; start : Source.Offset.t }
  | Declared_in_instance of { index : int }
  | Declared_in_parameter of { index : int }

type functor_ = {
  module_id : Module_id.t;
  place : functor_place;
  name : string;
  in_modules : string list;
  written_in : written_in;
}

and written_in = File_top | Body_of of functor_ | Application of t

and identity =
  | File of Module_id.t
  | C_headers of Header_id.t list
  | Module of { instance : Instance_id.t; written_in : written_in }
  | Parameter of Instance_id.t

and t = { functor_ : functor_; arguments : argument list }
and argument = { identity : identity; inside : segment list }
and segment = Name of string | Applied of t

type user = Body_of of functor_ | Definition_of of functor_
type step = { user : user; leads_to : functor_; given_to : functor_ option }

let functor_of_user = function
  | Body_of functor_ | Definition_of functor_ -> functor_

let is_of_parameter { place; _ } =
  match place with
  | Declared_in_parameter _ -> true
  | Written_at _ | Declared_in_instance _ -> false

let compare_places a b =
  match (a, b) with
  | Written_at a, Written_at b -> (
      match Stdlib.compare a.origin b.origin with
      | 0 -> Source.Offset.compare a.start b.start
      | order -> order)
  | ( (Declared_in_instance { index = a } | Declared_in_parameter { index = a }),
      (Declared_in_instance { index = b } | Declared_in_parameter { index = b })
    ) ->
      Int.compare a b
  | Written_at _, (Declared_in_instance _ | Declared_in_parameter _) -> -1
  | (Declared_in_instance _ | Declared_in_parameter _), Written_at _ -> 1

let compare_functors a b =
  match Module_id.compare a.module_id b.module_id with
  | 0 -> compare_places a.place b.place
  | order -> order

let equal_functors a b = compare_functors a b = 0

module Ordered_functors = struct
  type t = functor_

  let compare = compare_functors
end

module Functor_map = Map.Make (Ordered_functors)
module Functor_set = Set.Make (Ordered_functors)

let rec compare_identities a b =
  match (a, b) with
  | File a, File b -> Module_id.compare a b
  | C_headers a, C_headers b -> List.compare Header_id.compare a b
  | Module a, Module b -> (
      match Instance_id.compare a.instance b.instance with
      | 0 -> compare_written_in a.written_in b.written_in
      | order -> order)
  | Parameter a, Parameter b -> Instance_id.compare a b
  | File _, (C_headers _ | Module _ | Parameter _)
  | C_headers _, (Module _ | Parameter _)
  | Module _, Parameter _ ->
      -1
  | C_headers _, File _
  | Module _, (File _ | C_headers _)
  | Parameter _, (File _ | C_headers _ | Module _) ->
      1

and compare a b =
  if a == b then 0
  else
    match compare_functors a.functor_ b.functor_ with
    | 0 -> (
        match
          compare_written_in a.functor_.written_in b.functor_.written_in
        with
        | 0 ->
            List.compare
              (fun a b -> compare_identities a.identity b.identity)
              a.arguments b.arguments
        | order -> order)
    | order -> order

(* The two are of one functor or one module, so what is around that is one functor
   too. *)
and compare_written_in a b =
  match (a, b) with
  | File_top, File_top | Body_of _, Body_of _ -> 0
  | Application a, Application b -> compare a b
  | File_top, (Body_of _ | Application _) | Body_of _, Application _ -> -1
  | Body_of _, File_top | Application _, (File_top | Body_of _) -> 1

let equal a b = compare a b = 0

module Ordered = struct
  type nonrec t = t

  let compare = compare
end

module Set = Set.Make (Ordered)
module Map = Map.Make (Ordered)

let functor_around { written_in; _ } =
  match written_in with
  | File_top -> None
  | Body_of functor_ | Application { functor_; _ } -> Some functor_

let rec functors_around functor_ =
  match functor_around functor_ with
  | None -> []
  | Some around -> around :: functors_around around

let path_in_body { in_modules; name; _ } = in_modules @ [ name ]

let path functor_ =
  functor_ :: functors_around functor_
  |> List.rev
  |> List.concat_map path_in_body

let rec is_in_functor { functor_ = { written_in; _ }; arguments } =
  is_in_body written_in
  || List.exists
       (fun { identity; _ } ->
         match identity with
         | Parameter _ -> true
         | Module { written_in; _ } -> is_in_body written_in
         | File _ | C_headers _ -> false)
       arguments

and is_in_body = function
  | File_top -> false
  | Body_of _ -> true
  | Application around -> is_in_functor around

let rec map_arguments f { functor_; arguments } =
  {
    functor_ =
      { functor_ with written_in = map_written_in f functor_.written_in };
    arguments = List.map (map_argument f) arguments;
  }

and map_written_in f = function
  | (File_top | Body_of _) as written_in -> written_in
  | Application around -> Application (map_arguments f around)

and map_argument f argument =
  match argument.identity with
  | Module ({ written_in = Application _ as written_in; _ } as module_) ->
      let written_in = map_written_in f written_in in
      { argument with identity = Module { module_ with written_in } }
  | File _ | C_headers _ | Parameter _
  | Module { written_in = File_top | Body_of _; _ } ->
      f argument

let rec of_functor functor_ t =
  if equal_functors functor_ t.functor_ then Some t
  else
    match t.functor_.written_in with
    | File_top | Body_of _ -> None
    | Application around -> of_functor functor_ around

let rec functor_inside functor_ ~outer ~argument =
  {
    functor_ with
    written_in = written_in_inside functor_.written_in ~outer ~argument;
  }

and written_in_inside written_in ~outer ~argument =
  match written_in with
  | File_top -> File_top
  | Body_of around ->
      of_functor around outer
      |> Option.fold ~none:written_in ~some:(fun t -> Application t)
  | Application around -> Application (inside around ~outer ~argument)

and argument_inside given ~outer ~argument =
  match given.identity with
  | Module ({ written_in; _ } as module_) ->
      let written_in = written_in_inside written_in ~outer ~argument in
      { given with identity = Module { module_ with written_in } }
  | File _ | C_headers _ | Parameter _ -> argument given

and inside { functor_; arguments } ~outer ~argument =
  {
    functor_ = functor_inside functor_ ~outer ~argument;
    arguments = List.map (argument_inside ~outer ~argument) arguments;
  }

let files_of { identity; _ } =
  match identity with
  | File module_id -> [ Named_file.Module module_id ]
  | Module { instance; _ } -> [ Module (Instance_id.module_id instance) ]
  | Parameter _ -> []
  | C_headers headers ->
      List.map (fun header -> Named_file.Header header) headers

let rec text ~file_name { functor_; arguments } =
  Format.asprintf "%s(%s)"
    (String.concat "::"
       (around_text ~file_name functor_.written_in @ path_in_body functor_))
    (List.map (argument_text ~file_name) arguments |> String.concat ", ")

and around_text ~file_name = function
  | File_top -> []
  | Body_of around -> path around
  | Application around -> [ text ~file_name around ]

and argument_text ~file_name ({ identity; inside } as argument) =
  let around =
    match identity with
    | Module { written_in; _ } -> around_text ~file_name written_in
    | File _ | C_headers _ | Parameter _ -> []
  in
  let inside = around @ List.map (segment_text ~file_name) inside in
  match files_of argument with
  | [] -> String.concat "::" inside
  | files ->
      (List.map file_name files |> String.concat ", ") :: inside
      |> String.concat "::"

and segment_text ~file_name = function
  | Name name -> name
  | Applied application -> text ~file_name application

let rec named_files segments =
  List.concat_map
    (function Name _ -> [] | Applied application -> files_in application)
    segments

and files_in { functor_; arguments } =
  let in_argument ({ identity; inside } as argument) =
    let around =
      match identity with
      | Module { written_in; _ } -> files_around written_in
      | File _ | C_headers _ | Parameter _ -> []
    in
    files_of argument @ around @ named_files inside
  in
  files_around functor_.written_in @ List.concat_map in_argument arguments

and files_around = function
  | File_top | Body_of _ -> []
  | Application around -> files_in around

let rec identity_text ({ identity; inside } as argument) =
  match identity with
  | File module_id -> Format.asprintf "file %s" (Module_id.text module_id)
  | C_headers headers ->
      List.map Header_id.text headers
      |> String.concat "\n"
      |> Format.asprintf "headers %s"
  (* The text of what is around it is hashed, as that can have the same in it again
     for each application that it went through. *)
  | Module { instance; written_in = Application around } ->
      Format.asprintf "module %s in %s, by %s of %s"
        (List.map (segment_text ~file_name:Named_file.name) inside
        |> String.concat "::")
        (Instance_id.module_id instance |> Module_id.text)
        (path around.functor_ |> String.concat "::")
        (arguments_text around |> Digest.string |> Digest.to_hex)
  | Module { instance; written_in = File_top | Body_of _ } | Parameter instance
    ->
      Instance_id.module_id instance
      |> Module_id.text
      |> Format.asprintf "module %s in %s"
           (argument_text ~file_name:Named_file.name argument)

and arguments_text { functor_; arguments } =
  let around =
    match functor_.written_in with
    | File_top -> []
    | Body_of around -> [ String.concat "::" (path around) ]
    | Application around ->
        [
          Format.asprintf "in %s\n%s"
            (String.concat "::" (path_in_body around.functor_))
            (arguments_text around);
        ]
  in
  around @ List.map identity_text arguments |> String.concat "\n"
