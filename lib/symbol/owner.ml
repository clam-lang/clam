type t =
  | File
  | Module of string list
  | Module_type
  | Parameter of string list
  | Functor of { name : string; path : string list }

let path = function
  | File | Module_type -> []
  | Module path | Parameter path -> path
  | Functor { name; path } -> name :: path

let inside t name =
  match t with
  | File -> Module [ name ]
  | Module path -> Module (path @ [ name ])
  | Module_type -> Module_type
  | Parameter path -> Parameter (path @ [ name ])
  | Functor { name = functor_; path } ->
      Functor { name = functor_; path = path @ [ name ] }
