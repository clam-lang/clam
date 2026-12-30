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
  | Function_for_abstract of { abstract : Symbol.t; signature : Ty.signature }
  | Body of body
  | Not_extern
  | Only_a_value
  | Only_extern_in_module

type compared_with = Implementation | Given_type

let member_text (member : Ty.member) =
  match member.name with
  | Some name -> Format.asprintf "`%s`" name
  | None -> "one with no name"

let members_text = function
  | [] -> "no members"
  | _ :: _ as members -> List.map member_text members |> String.concat ", "

let compared_with_text = function
  | Implementation -> "the module"
  | Given_type -> "the type given for it"

(* What the module type has in common with the module is not what differs, so it
   is written as the module's own. That can give two types of one module type the
   same text, as an owner has no name for a module type:

     module type Shapes {                                  in `impl`
         type Point = struct { int x; };                   impl::Point
         module inner : { type Point = struct { int x; }; };     impl::Point
     }

   Then the module type's own is shown. *)
let texts ~counterparts wanted found =
  let wanted_text, found_text =
    Ty.distinguishing_texts (Ty.substitute counterparts wanted) found
  in
  if String.equal wanted_text found_text then
    Ty.distinguishing_texts wanted found
  else (wanted_text, found_text)

let body_text ~compared_with ~counterparts body =
  let other = compared_with_text compared_with in
  match body with
  | Enumerators -> "the enumerators or their values are different"
  | Only_one_is_an_enum -> "only one of them is an enum"
  | Underlying { wanted; found } ->
      Format.asprintf "its values are `%a` in the module type, and `%a` in %s"
        Integer.pp wanted Integer.pp found other
  | Tags -> "the tags have different types"
  | Kinds -> "one is a `struct` and the other is not"
  | Packing -> "the members are not packed in the same way"
  | Not_in_header -> "its header does not say what is in it"
  | Member_names { wanted; found } ->
      Format.asprintf "the module type has %s, and %s has %s"
        (members_text wanted) other (members_text found)
  | Member_type { member; found } ->
      let wanted, found = texts ~counterparts member.slot found in
      Format.asprintf "%s is `%s` in the module type, and `%s` in %s"
        (member_text member) wanted found other
  | Member_bits member ->
      Format.asprintf "%s does not have the same bits" (member_text member)

let type_differs ~name ~at (wanted, found) =
  Diagnostic.error at
    ~label:(Format.asprintf "expected `%s`, found `%s`" wanted found)
    (Format.asprintf "`%s` does not have the type that the module type gives it"
       name)

let body_differs ~name ~compared_with ~counterparts ~at body =
  Diagnostic.error at ~label:"has another definition"
    ~notes:[ Note (body_text ~compared_with ~counterparts body) ]
    (Format.asprintf "`%s` is not defined as in the module type" name)

let not_extern ~name ~at =
  Diagnostic.error at ~label:"not `extern` in this module"
    ~notes:
      [
        Help "leave `extern` out of the module type, which allows a C function";
      ]
    (Format.asprintf "`%s` is `extern` in the module type" name)

let only_a_value ~name ~at =
  Diagnostic.error at
    ~label:(Format.asprintf "`%s` is a macro that is only a value here" name)
    (Format.asprintf "`%s` is a variable in the module type" name)

let only_extern_in_module ~name ~at =
  Diagnostic.error at ~label:"`extern` in this module"
    (Format.asprintf "`%s` is not `extern` in the module type" name)

let function_for_abstract ~name ~at abstract signature =
  let text =
    Format.asprintf "%a" Ty.pp_qualified (Ty.mutable_ (Function signature))
  in
  Diagnostic.error at
    ~label:(Format.asprintf "its `%s` is `%s`" name text)
    ~notes:
      [
        Help
          (Format.asprintf
             "write `type %s = %s;` in the module type, or make it a pointer \
              in the module: `%s*`"
             (Symbol.name abstract) text text);
      ]
    (Format.asprintf "a function type cannot be the abstract type `%s`" name)

let diagnostic ~name ~compared_with ~counterparts ~at = function
  | Type { wanted; found } ->
      type_differs ~name ~at (texts ~counterparts wanted found)
  | Signature { wanted; found } ->
      let as_slot signature = Ty.mutable_ (Function signature) in
      type_differs ~name ~at
        (texts ~counterparts (as_slot wanted) (as_slot found))
  | Function_for_abstract { abstract; signature } ->
      function_for_abstract ~name ~at abstract signature
  | Body body -> body_differs ~name ~compared_with ~counterparts ~at body
  | Not_extern -> not_extern ~name ~at
  | Only_a_value -> only_a_value ~name ~at
  | Only_extern_in_module -> only_extern_in_module ~name ~at
