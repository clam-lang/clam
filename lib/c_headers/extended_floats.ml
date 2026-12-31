let names =
  String.Set.of_list
    [
      "_Float16";
      "_Float32";
      "_Float64";
      "_Float128";
      "_Float32x";
      "_Float64x";
      "_Float128x";
    ]

(* The one that [ty] is itself, also by a typedef of it. *)
let rec name_of ty =
  Clang.typedef ty
  |> Option.and_then (fun typedef ->
      let name = Clang.name typedef in
      if String.Set.mem name names then Some name
      else name_of (Clang.underlying typedef))

let rec name_in ty =
  match name_of ty with
  | Some _ as name -> name
  | None -> (
      match Clang.shape ty with
      | Pointer inside | Array { element = inside; _ } | Unsized_array inside ->
          name_in inside
      | Function_type ->
          let { Clang.result; params; is_variadic = _ } = Clang.signature ty in
          List.find_map name_in (result :: params)
      | Void | Bool | Integer _ | Floating _ | Record _ | Enumeration _
      | Invalid | Unknown_shape ->
          None)

let rec leads_to_function ty =
  match Clang.shape ty with
  | Function_type -> true
  | Pointer inside | Array { element = inside; _ } | Unsized_array inside ->
      leads_to_function inside
  | Void | Bool | Integer _ | Floating _ | Record _ | Enumeration _ | Invalid
  | Unknown_shape ->
      false

(* C makes a pointer of a parameter that is an array. A `restrict` of the
   parameter itself has no meaning in a cast, and GCC warns of it. *)
let cast_of_argument ty =
  match (name_of ty, Clang.shape ty) with
  | None, (Pointer inside | Array { element = inside; _ } | Unsized_array inside)
    when Option.is_some (name_in inside) ->
      Some (Format.asprintf "typeof(%s)*" (Clang.text inside))
  | _ -> None

let of_function ty : (C_include.extended_float option, string) result =
  match name_in ty with
  | None -> Ok None
  | Some name ->
      let { Clang.result; params; is_variadic = _ } = Clang.signature ty in
      let is_converted ty = Option.is_some (name_of ty) in
      let has_no_cast ty =
        Option.is_some (name_in ty) && leads_to_function ty
      in
      if
        (Option.is_some (name_in result) && not (is_converted result))
        || List.exists has_no_cast params
      then Error name
      else Ok (Some { name; arguments_as = List.map cast_of_argument params })
