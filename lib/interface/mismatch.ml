module Diagnostic = Source.Diagnostic

type body =
  | Enumerators
  | Only_one_is_an_enum
  | Underlying of { wanted : Integer.t; found : Integer.t }
  | Tags
  | Kinds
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
  | Constant_value of {
      wanted : Interface_intf.Types.constant;
      found : Interface_intf.Types.constant;
    }
  | Only_a_value
  | Only_called of { type_in_c : string }
  | Only_extern_in_module
  | Not_noreturn
  | Only_noreturn_in_module
  | Param_name of Function_declarations.name_difference

type functor_declared_in = Interface | Module_type

type compared_with =
  | Implementation
  | Given_type
  | Definition
  | Parameter_declared_in of functor_declared_in

let member_text (member : Ty.member) =
  match member.name with
  | Some name -> Format.asprintf "`%s`" name
  | None -> "one with no name"

let members_text = function
  | [] -> "no members"
  | _ :: _ as members -> List.map member_text members |> String.concat ", "

type side = Wanted | Found

type sides = {
  wanted_in : string;
  found_in : string;
  right : side;  (** the one that messages take for right *)
  gives : string;  (** what that does, after "the type that ..." *)
}
(** What messages call the two that are compared. *)

let the_right_one { wanted_in; found_in; right; gives = _ } =
  match right with Wanted -> wanted_in | Found -> found_in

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

let sides = function
  | Implementation ->
      {
        wanted_in = "the module type";
        found_in = "the module";
        right = Wanted;
        gives = "the module type gives it";
      }
  | Given_type ->
      {
        wanted_in = "the module type";
        found_in = "the type given for it";
        right = Wanted;
        gives = "the module type gives it";
      }
  | Definition ->
      {
        wanted_in = "the interface";
        found_in = "the definition";
        right = Wanted;
        gives = "the interface declares";
      }
  | Parameter_declared_in Interface ->
      {
        wanted_in = "the definition";
        found_in = "the interface";
        right = Found;
        gives = "the interface declares";
      }
  | Parameter_declared_in Module_type ->
      {
        wanted_in = "the definition";
        found_in = "the module type";
        right = Found;
        gives = "the module type gives it";
      }

let body_text { wanted_in; found_in; right = _; gives = _ } ~counterparts body =
  match body with
  | Enumerators -> "the enumerators or their values are different"
  | Only_one_is_an_enum -> "only one of them is an enum"
  | Underlying { wanted; found } ->
      Format.asprintf "its values are `%a` in %s, and `%a` in %s" Integer.pp
        wanted wanted_in Integer.pp found found_in
  | Tags -> "the tags have different types"
  | Kinds -> "one is a `struct` and the other is not"
  | Not_in_header -> "its header does not say what is in it"
  | Member_names { wanted; found } ->
      Format.asprintf "%s has %s, and %s has %s" wanted_in (members_text wanted)
        found_in (members_text found)
  | Member_type { member; found } ->
      let wanted, found = texts ~counterparts member.slot found in
      Format.asprintf "%s is `%s` in %s, and `%s` in %s" (member_text member)
        wanted wanted_in found found_in
  | Member_bits member ->
      Format.asprintf "%s does not have the same bits" (member_text member)

let type_differs { gives; right; _ } ~name ~at (wanted, found) =
  let expected, found =
    match right with Wanted -> (wanted, found) | Found -> (found, wanted)
  in
  Diagnostic.error at
    ~label:(Format.asprintf "expected `%s`, found `%s`" expected found)
    (Format.asprintf "`%s` does not have the type that %s" name gives)

(* The enumerator that has the value of a constant of an enum, as `GREEN` for
   `constexpr Colour LAST = GREEN;`. A value of an enum is always one of its
   enumerators' in Clam, as [#to_enum] checks it. *)
let enumerator_text enums ({ id; _ } : Ty.enum) value =
  Symbol.Body_id.Map.find_opt id enums
  |> Option.and_then
       (List.find_opt (fun ({ value = other; _ } : Ty.enumerator) ->
            Z.equal value other))
  |> function
  | Some ({ name; _ } : Ty.enumerator) -> name
  | None -> failwith "a value of an enum that is not one of its enumerators"

(* Only a constant that a module type can have is compared by its value. An
   enumerator is compared with its enum. *)
let constant_text enums : Interface_intf.Types.constant -> string = function
  | Integer_constant { value; _ } -> Z.to_string value
  | Floating_constant { value; _ } ->
      Format.asprintf "%a" Floating.pp_value value
  | Bool_constant value -> Bool.to_string value
  | Enum_constant { enum; value } -> enumerator_text enums enum value
  | Null -> "nullptr"
  | Enumerator _ | C_string _ -> failwith "a constant compared by its value"

let value_differs { gives; right; _ } ~enums ~name ~at ~wanted ~found =
  let text = constant_text enums in
  let expected, found =
    match right with
    | Wanted -> (text wanted, text found)
    | Found -> (text found, text wanted)
  in
  Diagnostic.error at
    ~label:(Format.asprintf "expected `%s`, found `%s`" expected found)
    (Format.asprintf "`%s` does not have the value that %s" name gives)

let body_differs sides ~name ~counterparts ~at body =
  Diagnostic.error at ~label:"has another definition"
    ~notes:[ Note (body_text sides ~counterparts body) ]
    (Format.asprintf "`%s` is not defined as in %s" name (the_right_one sides))

let not_extern { wanted_in; _ } ~name ~at =
  Diagnostic.error at ~label:"not `extern` in this module"
    ~notes:
      [
        Help
          (Format.asprintf "leave `extern` out of %s, which allows a C function"
             wanted_in);
      ]
    (Format.asprintf "`%s` is `extern` in %s" name wanted_in)

let not_noreturn { wanted_in; found_in; _ } ~name ~at =
  Diagnostic.error at
    ~label:(Format.asprintf "`%s` can return in %s" name found_in)
    ~notes:
      [
        Note
          (Format.asprintf "what follows a call of `%s` in %s is never reached"
             name wanted_in);
      ]
    (Format.asprintf "`%s` is `noreturn` in %s" name wanted_in)

let only_noreturn_in_module { wanted_in; found_in; _ } ~name ~at =
  Diagnostic.error at
    ~label:(Format.asprintf "`%s` is not `noreturn` in %s" name wanted_in)
    (Format.asprintf "`%s` is `noreturn` in %s" name found_in)

let only_a_value { wanted_in; _ } ~name ~at =
  Diagnostic.error at
    ~label:(Format.asprintf "`%s` is a macro that is only a value here" name)
    (Format.asprintf "`%s` is a variable in %s" name wanted_in)

let only_extern_in_module { wanted_in; _ } ~name ~at =
  Diagnostic.error at ~label:"`extern` in this module"
    (Format.asprintf "`%s` is not `extern` in %s" name wanted_in)

let function_for_abstract { wanted_in; found_in; _ } ~name ~at abstract
    signature =
  let text =
    Format.asprintf "%a" Ty.pp_qualified (Ty.mutable_ (Function signature))
  in
  Diagnostic.error at
    ~label:(Format.asprintf "its `%s` is `%s`" name text)
    ~notes:
      [
        Help
          (Format.asprintf
             "write `type %s = %s;` in %s, or make it a pointer in %s: `%s*`"
             (Symbol.name abstract) text wanted_in found_in text);
      ]
    (Format.asprintf "a function type cannot be the abstract type `%s`" name)

let param_name_text = function
  | Some name -> Format.asprintf "`%s`" name
  | None -> "unnamed"

(* The member of the module type is the first declaration, and the module's
   function a later one. Which is right does not matter here, as both sides are
   named. *)
let param_name_differs { wanted_in; found_in; _ } ~name ~at
    ({ position; earlier; later } : Function_declarations.name_difference) =
  Diagnostic.error at
    ~label:
      (Format.asprintf "parameter %d is %s in %s, and %s in %s" position
         (param_name_text earlier) wanted_in (param_name_text later) found_in)
    (Format.asprintf "`%s` does not name its parameters as in %s" name wanted_in)

let diagnostic ~name ~compared_with ~counterparts ~enums ~at mismatch =
  let sides = sides compared_with in
  match mismatch with
  | Type { wanted; found } ->
      type_differs sides ~name ~at (texts ~counterparts wanted found)
  | Signature { wanted; found } ->
      let as_slot signature = Ty.mutable_ (Function signature) in
      type_differs sides ~name ~at
        (texts ~counterparts (as_slot wanted) (as_slot found))
  | Function_for_abstract { abstract; signature } ->
      function_for_abstract sides ~name ~at abstract signature
  | Body body -> body_differs sides ~name ~counterparts ~at body
  | Not_extern -> not_extern sides ~name ~at
  | Constant_value { wanted; found } ->
      value_differs sides ~enums ~name ~at ~wanted ~found
  | Only_a_value -> only_a_value sides ~name ~at
  | Only_called { type_in_c } ->
      Diagnostic.not_implemented at
        (Format.asprintf "giving a module `%s` with the C type `%s` is" name
           type_in_c)
  | Only_extern_in_module -> only_extern_in_module sides ~name ~at
  | Not_noreturn -> not_noreturn sides ~name ~at
  | Only_noreturn_in_module -> only_noreturn_in_module sides ~name ~at
  | Param_name difference -> param_name_differs sides ~name ~at difference
