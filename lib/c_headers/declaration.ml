let place_of cursor : C_include.place option =
  let { Clang.file; offset; _ } = Clang.place cursor in
  Option.map (fun file : C_include.place -> { file; offset }) file

(* Whether each C file has its own. A `static` function can use a macro, so its
   meaning can differ for each list of headers that it is read after. *)
let is_internal cursor = Clang.linkage cursor = Internal

let members_of cursor =
  Clang.children cursor
  |> List.filter (fun child ->
      Clang.kind child = Clang.Field || Clang.is_anonymous_member child)

let is_function_or_variable cursor =
  match Clang.kind cursor with Function | Variable -> true | _ -> false

let enumerators_of cursor =
  Clang.children cursor
  |> List.filter (fun child -> Clang.kind child = Clang.Enumerator)

(* The declaration of each name in an expression, a body or a type. *)
let rec references cursor =
  let inside = List.concat_map references (Clang.children cursor) in
  match Clang.kind cursor with
  | Reference | Type_reference -> Clang.referenced cursor :: inside
  | _ -> inside
