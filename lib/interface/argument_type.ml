module Diagnostic = Source.Diagnostic

let rejected ?(help = []) ~at ~name ty ~why ~can =
  Diagnostic.error at
    ~label:
      (Format.asprintf "its `%s` is `%a`, %s" name Ty.pp_qualified
         (Ty.mutable_ ty) why)
    ~notes:(Note (Format.asprintf "the body of the functor can %s" can) :: help)

let holding = Format.asprintf "hold a `%s` by value"

(* The module type hides it, as in `module int_ord : Ord { type Key = int; }`. *)
let is_hidden_by_module_type (ty : Ty.t) =
  match ty with
  | Abstract symbol -> (
      match Symbol.owner symbol with
      | Module _ -> true
      | In_file _ | Module_type | Parameter _ | Functor _ | Application _ ->
          false)
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Array _ | Slice _
  | Error ->
      false

let size_not_known ~at ~name ty =
  let help : Diagnostic.note list =
    if is_hidden_by_module_type ty then
      [
        Help
          (Format.asprintf
             "say what it is in the module type of the argument, as `S<%s = \
              int>` does"
             name);
      ]
    else []
  in
  rejected ~help ~at ~name ty ~why:"whose size is not known" ~can:(holding name)
    (Format.asprintf "the size of `%s` in this argument is not known" name)

let no_value ~at ~name ty =
  rejected ~at ~name ty ~why:"which has no values" ~can:(holding name)
    (Format.asprintf "`%s` in this argument is not a type of values" name)

let not_assignable ~at ~name ty =
  rejected ~at ~name ty ~why:"which has something `const` in it"
    ~can:(Format.asprintf "assign to a `%s`" name)
    (Format.asprintf "`%s` in this argument cannot be assigned" name)

let no_array structs ~at ~name (slot : Ty.slot) =
  let ({ size; alignment } as layout : Layout.t) =
    Layout.of_type (fun id -> Ty.Body_id.Map.find id structs) slot.ty
    |> Layout.with_alignment slot.alignment
  in
  if Layout.can_be_in_array layout then None
  else
    Diagnostic.error at
      ~label:
        (Format.asprintf "its `%s` is `%a`, of size %a and alignment %d" name
           Ty.pp_qualified slot Z.pp_print size alignment)
      ~notes:
        [
          Note
            (Format.asprintf "the body of the functor can have an array of `%s`"
               name);
        ]
      (Format.asprintf "`%s` in this argument cannot be in an array" name)
    |> Option.some

let without_size ~incomplete (ty : Ty.t) =
  match ty with
  | Void | Function _ -> Some no_value
  | _ when Option.is_some (incomplete ty) -> Some size_not_known
  | _ -> None

let has_size ~incomplete ty = Option.is_none (without_size ~incomplete ty)

(* [Matching] reports a function type, which no abstract type can be. *)
let check structs ~is_assignable ~incomplete ~at ~name
    ({ ty; _ } as slot : Ty.slot) =
  match (ty, without_size ~incomplete ty) with
  | Function _, _ -> None
  | _, Some error -> Some (error ~at ~name ty)
  | _, None when not (is_assignable slot) -> Some (not_assignable ~at ~name ty)
  | _, None -> (
      match slot.alignment with
      | Own | Less _ -> None
      | More _ -> no_array structs ~at ~name slot)
