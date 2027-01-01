let element structs ~(array : Ty.slot) ty =
  let alignment : Ty.alignment =
    match array.alignment with
    | Own -> Own
    | (Less _ | More _) as array ->
        Layout.of_type structs ty |> Layout.alignment_of_element ~array
  in
  Ty.mutable_ ty |> Ty.inside array.access |> Ty.aligned alignment

let element_behind structs pointer =
  let first = Ty.pointee pointer in
  element structs ~array:first first.ty

let member structs ~(outer : Ty.slot) (declared : Ty.slot) =
  let alignment : Ty.alignment =
    match outer.alignment with
    | Own | More _ -> declared.alignment
    | Less _ as outer ->
        Layout.of_type structs declared.ty
        |> Layout.alignment_of_member ~outer ~declared:declared.alignment
  in
  Ty.inside outer.access declared |> Ty.aligned alignment
