type t = File | Module of string list | Module_type

let path = function File | Module_type -> [] | Module path -> path
