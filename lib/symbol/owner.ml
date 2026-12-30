type declared = By_body | By_module_type

type t =
  | In_file of string list
  | Module of string list
  | Module_type
  | Parameter of { of_functor : string list; path : string list }
  | Functor of {
      functor_ : Application.functor_;
      path : string list;
      declared : declared;
    }
  | Application of {
      application : Application.t;
      path : string list;
      declared : declared;
    }

let segments t : Application.segment list =
  let names = List.map (fun name -> Application.Name name) in
  match t with
  | Module_type -> []
  | In_file path | Module path | Parameter { path; _ } -> names path
  | Functor { functor_; path; declared = _ } ->
      names (Application.path functor_ @ path)
  | Application { application; path; declared = _ } ->
      Applied application :: names path

let path t =
  segments t |> List.map (Application.segment_text ~file_name:Named_file.name)

let inside t name =
  match t with
  | In_file path | Module path -> Module (path @ [ name ])
  | Module_type -> Module_type
  | Parameter { of_functor; path } ->
      Parameter { of_functor; path = path @ [ name ] }
  | Functor { functor_; path; declared = _ } ->
      Functor { functor_; path = path @ [ name ]; declared = By_module_type }
  | Application { application; path; declared = _ } ->
      Application
        { application; path = path @ [ name ]; declared = By_module_type }

let with_body t name =
  match t with
  | In_file path -> In_file (path @ [ name ])
  | Functor { functor_; path; declared = _ } ->
      Functor { functor_; path = path @ [ name ]; declared = By_body }
  | Module _ | Module_type | Parameter _ | Application _ ->
      failwith "a module that is written in neither a file nor a functor"

let seen_from_outside = function
  | In_file (_ :: _ as path) -> Module path
  | Functor { functor_; path = _ :: _ as path; declared = _ } ->
      Functor { functor_; path; declared = By_module_type }
  | Functor { path = []; _ } as t -> t
  | In_file [] | Module _ | Module_type | Parameter _ | Application _ ->
      failwith
        "a module type for what is the body of neither a module nor a functor"

let parameters_of functor_ =
  Parameter { of_functor = Application.path functor_; path = [] }

let in_application t ~made =
  match t with
  | Functor { path; _ } -> List.fold ~init:made inside path
  | In_file _ | Module _ | Module_type | Parameter _ | Application _ ->
      failwith "a name that is not from the body of a functor"

let application = function
  | Application { application; _ } -> Some application
  | In_file _ | Module _ | Module_type | Parameter _ | Functor _ -> None

let unapply = function
  | Application { application; path; declared } ->
      Some
        ( application,
          Functor { functor_ = application.functor_; path; declared } )
  | In_file _ | Module _ | Module_type | Parameter _ | Functor _ -> None

let apply t application =
  match t with
  | Functor { functor_; path; declared } ->
      Application.of_functor functor_ application
      |> Option.fold ~none:t ~some:(fun application ->
          Application { application; path; declared })
  | Application { path; declared; application = _ } ->
      Application { application; path; declared }
  | In_file _ | Module _ | Module_type | Parameter _ ->
      failwith "a type that is not from the body of a functor"
