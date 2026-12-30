type t = { mutable known : string option String.Map.t }

let create () = { known = String.Map.empty }

(* Whether any part of a variable of this type can be assigned to. What a
   pointer in it points to is no part of it. *)
let rec can_change ty =
  (not (Clang.is_const ty))
  &&
  match Clang.shape ty with
  | Array { element; _ } | Unsized_array element -> can_change element
  | Record record ->
      Clang.definition record
      |> Option.value ~default:record
      |> Declaration.members_of
      |> List.exists (fun member -> can_change (Clang.type_ member))
  | Void | Bool | Integer _ | Floating _ | Pointer _ | Enumeration _
  | Function_type | Invalid | Unknown_shape ->
      true

(* What a use of an expression evaluates, with the expression itself. That is all
   in it, but for the operand of a `sizeof`: `sizeof(counter)` does not read
   `counter`. C does evaluate the length in `sizeof(int[counter])`, and clang then
   does not know the size. *)
let rec evaluated cursor =
  match Clang.kind cursor with
  | Size when Option.is_some (Clang.integer_value cursor) -> [ cursor ]
  | _ -> cursor :: List.concat_map evaluated (Clang.children cursor)

let is_number variable =
  Option.is_some (Clang.integer_value variable)
  || Option.is_some (Clang.floating_value variable)

let rec of_variable t variable =
  let name = Clang.name variable in
  match String.Map.find_opt name t.known with
  | Some found -> found
  | None ->
      (* One can have its own address in it: `static void* const self = &self;` *)
      t.known <- String.Map.add name None t.known;
      let found =
        if not (Declaration.is_internal variable) then None
        else if can_change (Clang.type_ variable) then Some name
        else of_initializer t ~name variable
      in
      t.known <- String.Map.add name found t.known;
      found

and of_initializer t ~name variable =
  let variable = Clang.definition variable |> Option.value ~default:variable in
  if is_number variable then None
  else
    let parts = evaluated variable in
    let is_changeable_literal part =
      Clang.kind part = Compound_literal && can_change (Clang.type_ part)
    in
    if List.exists is_changeable_literal parts then Some name
    else of_references t parts

and of_references t parts =
  parts
  |> List.filter (fun part -> Clang.kind part = Clang.Reference)
  |> List.map Clang.referenced
  |> List.filter (fun declaration -> Clang.kind declaration = Clang.Variable)
  |> List.find_map (of_variable t)

let of_macro t probe = of_references t (evaluated probe)
