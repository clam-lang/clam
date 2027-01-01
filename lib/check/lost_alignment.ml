type alignment = Bytes of int | Of_unread_struct
type t = { asked : alignment; promised : alignment; typedef : string option }

(* The type of a pointer or a slice with [change] made to what it points to. *)
let rec with_pointee change : Ty.t -> Ty.t option = function
  | Pointer pointer -> Some (Ty.pointer_to (change (Ty.pointee pointer)))
  | Slice slice -> Some (Ty.slice_of (change (Ty.element slice)))
  | Optional ty ->
      with_pointee change ty |> Option.map (fun ty : Ty.t -> Optional ty)
  | Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Error ->
      None

let rec pointee : Ty.t -> Ty.slot option = function
  | Pointer pointer -> Some (Ty.pointee pointer)
  | Slice slice -> Some (Ty.element slice)
  | Optional ty -> pointee ty
  | Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Error ->
      None

let alignment st ({ ty; alignment; _ } : Ty.slot) =
  match (alignment, State.layout_of st ty) with
  | (Less bytes | More bytes), _ -> Bytes bytes
  | Own, Some { alignment; size = _ } -> Bytes alignment
  | Own, None -> Of_unread_struct

(* A value that is read from an array converts to a slice of its elements, which
   have the alignment of [found]. *)
let between (st : State.t) ~expected ~(found : Ty.slot) =
  let of_found =
    match found.ty with
    | Array { element; _ } ->
        Some (Ty.mutable_ element |> Ty.aligned found.alignment)
    | _ -> pointee found.ty
  in
  match (pointee expected, of_found) with
  | Some into, Some from
    when not (Qualifier.promises ~from:from.alignment ~into:into.alignment) ->
      let aligned = Ty.aligned into.alignment in
      let converts (from : Ty.slot) =
        Ty.agrees expected from.ty || Ty.coerces ~from ~into:expected
      in
      let would_convert =
        match found.ty with
        | Array _ -> converts (aligned found)
        | ty ->
            with_pointee aligned ty
            |> Option.exists (fun ty -> converts (Ty.mutable_ ty))
      in
      if would_convert then
        Some
          {
            asked = alignment st into;
            promised = alignment st from;
            typedef = st.declarations.aligned_typedef into;
          }
      else None
  | _, _ -> None
