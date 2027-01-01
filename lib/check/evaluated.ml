open Core_eval

let ( let* ) = Result.bind

let all f list =
  List.fold_right
    (fun x rest ->
      let* rest = rest in
      let* y = f x in
      Ok (y :: rest))
    list (Ok [])

let text_pointer element units ~index =
  Pointer
    {
      target = Text { element; units };
      path = [ Element { index; length = Iarray.length units + 1 } ];
      pointee = Integer element;
    }

let parts indexed =
  let* set =
    all
      (fun (i, value) ->
        let* value = value in
        Ok (i, value))
      indexed
  in
  Ok (Parts { set = Parts.of_list set; rest = Zero })

let member_ty (member : Ty.member) = Ty.drop_outer_restrict member.slot.ty

let rec argument structs (ty : Ty.t) (value : Typed.constant) =
  match (value, ty) with
  | Int_value { ty; value }, _ -> Ok (Integer { ty; value })
  | Floating_value { ty; value }, _ -> Ok (Floating { ty; value })
  | Bool_value b, _ -> Ok (Bool b)
  | Null_value _, _ -> Ok Null
  | Function_address { symbol; _ }, _ -> Ok (Function (Native symbol))
  | Text_value { element; units; _ }, _ ->
      Ok (text_pointer element units ~index:0)
  | Address _, _ -> Error Constant.Variable_argument
  | Zero_value, _ -> Ok (Filled Zero)
  | Array_value values, Array { element; _ } ->
      parts
        (List.mapi (fun i value -> (i, argument structs element value)) values)
  | Struct_value values, Struct id ->
      List.map2
        (fun (i, member) value ->
          (i, argument structs (member_ty member) value))
        (Ty.members structs id) values
      |> parts
  | Union_value { member; value }, Union id ->
      let ty =
        member_ty (Iarray.get (Ty.all_members structs id) member.index)
      in
      let* value = argument structs ty value in
      Ok (Union { member = member.index; value })
  | Case_value { case; payload; _ }, Enum_union id ->
      let ty = member_ty (Iarray.get (Ty.all_members structs id) case.index) in
      let* payload =
        match payload with
        | None -> Ok (Filled Zero)
        | Some payload -> argument structs ty payload
      in
      Ok (Case { case = case.index; payload })
  | Slice_value { elements = Text_units units; length; element }, _ -> (
      match element.ty with
      | Integer element ->
          parts
            [
              (0, Ok (text_pointer element units ~index:0));
              (1, Ok (Integer { ty = Integer.size; value = Z.of_int length }));
            ]
      | _ -> failwith "text of what is not a character")
  | Slice_value { elements = Unnamed _ | Starting_at _; _ }, _ ->
      Error Slice_argument
  | (Array_value _ | Struct_value _ | Union_value _ | Case_value _), _ ->
      failwith "a constant of another type"

let zero_of (ty : Ty.t) : Typed.constant =
  match ty with
  | Integer ty | Enum { underlying = ty; _ } -> Int_value { ty; value = Z.zero }
  | Floating ty -> Floating_value { ty; value = Floating.zero }
  | Bool -> Bool_value false
  | Pointer _ | Optional _ | Nullptr -> Null_value ty
  | Slice slice ->
      Slice_value
        {
          element = Ty.element slice;
          elements = Unnamed (Iarray.of_list []);
          length = 0;
        }
  | Struct _ | Union _ | Enum_union _ | Array _ | Void -> Zero_value
  | Function _ | Abstract _ | Error -> failwith "a value of a type with none"

let rec result structs (ty : Ty.t) (value : value) : (Typed.constant, _) result
    =
  match (value, ty) with
  | Filled Zero, _ -> Ok (zero_of ty)
  | Filled Unset, _ -> failwith "a result with a part that was never set"
  | Integer { value; _ }, (Integer ty | Enum { underlying = ty; _ }) ->
      Ok (Typed.Int_value { ty; value })
  | Floating { ty; value }, _ -> Ok (Typed.Floating_value { ty; value })
  | Bool b, _ -> Ok (Typed.Bool_value b)
  | Null, _ -> Ok (Typed.Null_value ty)
  | Function (Native symbol), _ -> Ok (Typed.Function_address { symbol; ty })
  | ( Function
        (C_symbol _ | Header_function _ | Header_variable _ | Header_macro _),
      _ ) ->
      Error Constant.C_function_result
  | Alignment _, _ | Pointer { target = Nowhere; _ }, _ ->
      Error Not_constant_result
  | Pointer { target = Local _; _ }, _ -> Error Points_into_evaluation
  | Pointer { target = Text { element; units }; path; _ }, _ ->
      let index = text_index path in
      let units =
        Iarray.sub units ~pos:index ~len:(Iarray.length units - index)
      in
      Ok (Typed.Text_value { element; units; ty })
  | Parts { set; rest }, Slice slice -> slice_result slice ~set ~rest
  | Parts { set; rest }, Array { element; length } ->
      let* values =
        all
          (fun i -> result structs element (part set rest i))
          (List.init length Fun.id)
      in
      Ok (Typed.Array_value values)
  | Parts { set; rest }, Struct id ->
      let* values =
        all
          (fun (i, member) ->
            result structs (member_ty member) (part set rest i))
          (Ty.members structs id)
      in
      Ok (Typed.Struct_value values)
  | Union { member; value }, Union id ->
      let found = Iarray.get (Ty.all_members structs id) member in
      let* value = result structs (member_ty found) value in
      Ok
        (Typed.Union_value
           { member = Expression.typed_member member found; value })
  | Case { case; payload }, Enum_union id ->
      let found = Iarray.get (Ty.all_members structs id) case in
      let* payload =
        match member_ty found with
        | Void -> Ok None
        | ty ->
            let* payload = result structs ty payload in
            Ok (Some payload)
      in
      Ok
        (Typed.Case_value
           { union = id; case = Expression.typed_member case found; payload })
  | (Integer _ | Parts _ | Union _ | Case _), _ ->
      failwith "a value of another type"

and part set rest i =
  Parts.find_opt i set |> Option.value ~default:(Filled rest)

and text_index = function
  | [ Element { index; _ } ] -> index
  | [] | (Field _ | Alternative _ | Payload _) :: _ | Element _ :: _ :: _ ->
      failwith "a path into a string literal that is not an index"

(* A slice of length 0 needs no pointer, which is then only an [Alignment]. *)
and slice_result slice ~set ~rest =
  let element = Ty.element slice in
  match (part set rest 1, part set rest 0) with
  | Integer { value; _ }, _ when Z.equal value Z.zero ->
      Ok
        (Typed.Slice_value
           { element; elements = Unnamed (Iarray.of_list []); length = 0 })
  | Integer { value; _ }, Pointer { target = Text { units; _ }; path; _ } ->
      let length = Z.to_int value in
      let units = Iarray.sub units ~pos:(text_index path) ~len:length in
      Ok (Typed.Slice_value { element; elements = Text_units units; length })
  | Integer _, Pointer { target = Local _; _ } -> Error Points_into_evaluation
  | Filled Unset, _ | Integer _, Filled Unset ->
      failwith "a slice with a part that was never set"
  | Integer _, _ -> Error Not_constant_result
  | ( ( Floating _ | Bool _ | Null | Function _ | Pointer _ | Alignment _
      | Parts _ | Union _ | Case _
      | Filled Zero ),
      _ ) ->
      failwith "a slice of another value"
