module Diagnostic = Source.Diagnostic

type body =
  | Enumerators
  | Only_one_is_an_enum
  | Underlying of { wanted : Integer.t; found : Integer.t }
  | Tags
  | Kinds
  | Packing
  | Not_in_header
  | Member_names of { wanted : Ty.member list; found : Ty.member list }
  | Member_type of { member : Ty.member; found : Ty.slot }
  | Member_bits of Ty.member

type t =
  | Type of { wanted : Ty.slot; found : Ty.slot }
  | Signature of { wanted : Ty.signature; found : Ty.signature }
  | Body of body
  | Not_extern

let slot_texts wanted found =
  let text pp = Format.asprintf "%a" pp in
  if String.equal (text Ty.pp_slot wanted) (text Ty.pp_slot found) then
    (text Ty.pp_qualified wanted, text Ty.pp_qualified found)
  else (text Ty.pp_slot wanted, text Ty.pp_slot found)

let member_text (member : Ty.member) =
  match member.name with
  | Some name -> Format.asprintf "`%s`" name
  | None -> "one with no name"

let members_text = function
  | [] -> "no members"
  | _ :: _ as members -> List.map member_text members |> String.concat ", "

let body_text = function
  | Enumerators -> "the enumerators or their values are different"
  | Only_one_is_an_enum -> "only one of them is an enum"
  | Underlying { wanted; found } ->
      Format.asprintf
        "its values are `%a` in the module type, and `%a` in the module"
        Integer.pp wanted Integer.pp found
  | Tags -> "the tags have different types"
  | Kinds -> "one is a `struct` and the other is not"
  | Packing -> "the members are not packed in the same way"
  | Not_in_header -> "its header does not say what is in it"
  | Member_names { wanted; found } ->
      Format.asprintf "the module type has %s, and the module has %s"
        (members_text wanted) (members_text found)
  | Member_type { member; found } ->
      let wanted, found = slot_texts member.slot found in
      Format.asprintf "%s is `%s` in the module type, and `%s` in the module"
        (member_text member) wanted found
  | Member_bits member ->
      Format.asprintf "%s does not have the same bits" (member_text member)

let type_differs ~name ~at (wanted, found) =
  Diagnostic.error at
    ~label:(Format.asprintf "expected `%s`, found `%s`" wanted found)
    (Format.asprintf "`%s` does not have the type that the module type gives it"
       name)

let body_differs ~name ~at body =
  Diagnostic.error at ~label:"has another definition"
    ~notes:[ Note (body_text body) ]
    (Format.asprintf "`%s` is not defined as in the module type" name)

let not_extern ~name ~at =
  Diagnostic.error at ~label:"not `extern` in this module"
    ~notes:
      [
        Help "leave `extern` out of the module type, which allows a C function";
      ]
    (Format.asprintf "`%s` is `extern` in the module type" name)

let diagnostic ~name ~at = function
  | Type { wanted; found } -> type_differs ~name ~at (slot_texts wanted found)
  | Signature { wanted; found } ->
      let as_slot signature = Ty.mutable_ (Function signature) in
      type_differs ~name ~at (slot_texts (as_slot wanted) (as_slot found))
  | Body body -> body_differs ~name ~at body
  | Not_extern -> not_extern ~name ~at
