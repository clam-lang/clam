type t =
  | In_file of string list
  | Module of string list
  | Module_type
  | Parameter of string list
  | Functor of { functor_ : Application.functor_; path : string list }
  | Application of { application : Application.t; path : string list }

let segments t : Application.segment list =
  let names = List.map (fun name -> Application.Name name) in
  match t with
  | Module_type -> []
  | In_file path | Module path | Parameter path -> names path
  | Functor { functor_; path } -> names (Application.path functor_ @ path)
  | Application { application; path } -> Applied application :: names path

let path t =
  segments t |> List.map (Application.segment_text ~file_name:Named_file.name)

let inside t name =
  match t with
  | In_file path | Module path -> Module (path @ [ name ])
  | Module_type -> Module_type
  | Parameter path -> Parameter (path @ [ name ])
  | Functor { functor_; path } -> Functor { functor_; path = path @ [ name ] }
  | Application { application; path } ->
      Application { application; path = path @ [ name ] }

let with_body t name =
  match t with
  | In_file path -> In_file (path @ [ name ])
  | Functor _ -> inside t name
  | Module _ | Module_type | Parameter _ | Application _ ->
      failwith "a module that is written in neither a file nor a functor"

let seen_from_outside = function
  | In_file (_ :: _ as path) -> Module path
  | Functor _ as t -> t
  | In_file [] | Module _ | Module_type | Parameter _ | Application _ ->
      failwith
        "a module type for what is the body of neither a module nor a functor"

let in_application t ~made =
  match t with
  | Functor { path; _ } -> List.fold ~init:made inside path
  | In_file _ | Module _ | Module_type | Parameter _ | Application _ ->
      failwith "a name that is not from the body of a functor"

let application = function
  | Application { application; _ } -> Some application
  | In_file _ | Module _ | Module_type | Parameter _ | Functor _ -> None

let unapply = function
  | Application { application; path } ->
      Some (application, Functor { functor_ = application.functor_; path })
  | In_file _ | Module _ | Module_type | Parameter _ | Functor _ -> None

let apply t application =
  match t with
  | Functor { functor_; path } ->
      Application.of_functor functor_ application
      |> Option.fold ~none:t ~some:(fun application ->
          Application { application; path })
  | Application { path; _ } -> Application { application; path }
  | In_file _ | Module _ | Module_type | Parameter _ ->
      failwith "a type that is not from the body of a functor"
