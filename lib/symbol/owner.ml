type t =
  | File
  | Module of string list
  | Module_type
  | Parameter of string list
  | Functor of { name : string; path : string list }
  | Application of { application : Application.t; path : string list }

let segments t : Application.segment list =
  let names = List.map (fun name -> Application.Name name) in
  match t with
  | File | Module_type -> []
  | Module path | Parameter path -> names path
  | Functor { name; path } -> names (name :: path)
  | Application { application; path } -> Applied application :: names path

let path t =
  segments t |> List.map (Application.segment_text ~file_name:Named_file.name)

let inside t name =
  match t with
  | File -> Module [ name ]
  | Module path -> Module (path @ [ name ])
  | Module_type -> Module_type
  | Parameter path -> Parameter (path @ [ name ])
  | Functor { name = functor_; path } ->
      Functor { name = functor_; path = path @ [ name ] }
  | Application { application; path } ->
      Application { application; path = path @ [ name ] }

let in_application t ~made =
  match t with
  | Functor { path; _ } -> List.fold ~init:made inside path
  | File | Module _ | Module_type | Parameter _ | Application _ ->
      failwith "a name that is not from the body of a functor"

let application = function
  | Application { application; _ } -> Some application
  | File | Module _ | Module_type | Parameter _ | Functor _ -> None

let unapply = function
  | Application { application; path } ->
      Some (application, Functor { name = application.functor_.name; path })
  | File | Module _ | Module_type | Parameter _ | Functor _ -> None

let apply t application =
  match t with
  | Functor { path; _ } -> Application { application; path }
  | Application { path; _ } -> Application { application; path }
  | File | Module _ | Module_type | Parameter _ ->
      failwith "a type that is not from the body of a functor"
