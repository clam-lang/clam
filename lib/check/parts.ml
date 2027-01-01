let element layout_of ~(array : Ty.slot) ty =
  let alignment : Ty.alignment =
    match array.alignment with
    | Own -> Own
    | (Less _ | More _) as array ->
        layout_of ty |> Layout.alignment_of_element ~array
  in
  Ty.mutable_ ty |> Ty.inside array.access |> Ty.aligned alignment

let element_behind layout_of pointer =
  let first = Ty.pointee pointer in
  element layout_of ~array:first first.ty

let member layout_of ~(outer : Ty.slot) (declared : Ty.slot) =
  let alignment : Ty.alignment =
    match outer.alignment with
    | Own | More _ -> declared.alignment
    | Less _ as outer ->
        layout_of declared.ty
        |> Layout.alignment_of_member ~outer ~declared:declared.alignment
  in
  Ty.inside outer.access declared |> Ty.aligned alignment
