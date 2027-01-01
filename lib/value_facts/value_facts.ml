module Body_id = Symbol.Body_id

(* [of_body] says what is true of a struct, a union or an enum union, and is asked
   once for each. *)
let once_for_each_body of_body =
  let known = ref Body_id.Map.empty in
  fun id ->
    match Body_id.Map.find_opt id !known with
    | Some answer -> answer
    | None ->
        let answer = of_body id in
        known := Body_id.Map.add id answer !known;
        answer

let known_body body_of id : Ty.body =
  match body_of id with
  | Some body -> body
  | None -> failwith "a value of a struct whose members are not known"

(* The members that are values: not the padding of a bit-field with no name. *)
let for_all_members body ~holds =
  Ty.members_of body
  |> Iarray.for_all (fun (member : Ty.member) ->
      Ty.is_padding member || holds member.slot)

let is_assignable body_of =
  let rec holds ({ ty; access; alignment = _ } : Ty.slot) =
    match access.constness with Const -> false | Mutable -> type_holds ty
  and type_holds : Ty.t -> bool = function
    | Struct id | Union id | Enum_union id -> Lazy.force of_body id
    | Optional ty | Array { element = ty; _ } -> type_holds ty
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Slice _ | Nullptr
    | Function _ | Enum _ | Abstract _ | Error ->
        true
  and of_body =
    lazy
      (once_for_each_body (fun id ->
           for_all_members (known_body body_of id) ~holds))
  in
  holds

let has_size_zero body_of =
  let rec holds : Ty.t -> bool = function
    | Struct id | Union id -> Lazy.force of_body id
    | Array { element; _ } -> holds element
    | Void -> true
    | Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Slice _ | Nullptr
    | Function _ | Enum _ | Enum_union _ | Abstract _ | Error ->
        false
  and of_member ({ slot; bits; _ } : Ty.member) =
    match bits with Some { width; _ } -> width = 0 | None -> holds slot.ty
  and of_body =
    lazy
      (once_for_each_body (fun id ->
           body_of id
           |> Option.exists (fun body ->
               Iarray.for_all of_member (Ty.members_of body))))
  in
  holds

let has_zero body_of ~enumerators =
  let rec holds : Ty.t -> bool = function
    | Integer _ | Floating _ | Bool | Optional _ | Error -> true
    | Struct id | Union id -> Lazy.force of_body id
    | Array { element; _ } -> holds element
    | Enum { id; _ } ->
        enumerators id
        |> List.exists (fun ({ value; _ } : Ty.enumerator) ->
            Z.equal value Z.zero)
    | Void | Pointer _ | Nullptr | Function _ | Enum_union _ | Abstract _
    | Slice _ ->
        false
  and of_body =
    lazy
      (once_for_each_body (fun id ->
           for_all_members (known_body body_of id) ~holds:(fun { ty; _ } ->
               holds ty)))
  in
  holds
