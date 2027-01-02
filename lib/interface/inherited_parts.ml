module Body_id = Symbol.Body_id
module Diagnostic = Source.Diagnostic

type known = {
  loaded : Modules.Loaded.t;
  type_of : Symbol.t -> Ty.slot;
  value : Symbol.t -> Interface_intf.Types.value option;
  structs : Ty.structs;
  types_of_definition : Modules.paired list -> Parameter_types.t;
}

type inherited = { name : string; slot : Ty.slot }
(** A type that the `.clmi` defines, or what is in a module type there. *)

let written symbol =
  Symbol.Owner.path (Symbol.owner symbol) @ [ Symbol.name symbol ]
  |> String.concat "::"

let not_asked_for ~parameter ~inherited symbol at =
  Diagnostic.error at
    ~label:
      (Format.asprintf "does not have the `%s` of the interface"
         (Symbol.name symbol))
    ~notes:
      [
        Note
          (Format.asprintf
             "the body inherits `%s`, which the interface defines with `%s`"
             inherited (written symbol));
      ]
    (Format.asprintf
       "parameter `%s` does not ask for `%s`, which the body needs" parameter
       (Symbol.name symbol))

(* Calls [missing] with each part of a parameter in [slot] that the definition does
   not ask for, also in the members of the structs that are of no parameter. *)
let iter_missing known ~of_definition ~missing slot =
  let seen = ref Body_id.Set.empty in
  let rec parts : Ty.substitution =
    {
      whole =
        (fun ty ->
          match Parameter_types.find of_definition ty with
          | Same_parts -> None
          | Type slot -> Some slot
          | Missing part ->
              missing (Parameter_types.name of_definition part);
              None);
      abstract = (fun symbol -> Ty.mutable_ (Abstract symbol));
      body =
        (fun id ->
          (match Body_id.owner id with
          | Module_type | Functor _ -> members id
          | In_file _ | Module _ | Parameter _ | Application _ -> ());
          id);
    }
  and members id =
    if not (Body_id.Set.mem id !seen) then (
      seen := Body_id.Set.add id !seen;
      Body_id.Map.find_opt id known.structs
      |> Option.iter (fun body -> ignore (Ty.substitute_body parts body)))
  in
  ignore (Ty.substitute parts slot)

let inherited_types known ~declared ~inherited ~shown =
  Modules.entities declared
  |> List.filter_map (fun ({ symbol; kind; _ } : Modules.entity) ->
      match
        ( kind,
          Modules.symbol_in inherited symbol,
          Modules.symbol_in shown symbol )
      with
      | Type, Some ours, Some own when Symbol.equal ours own ->
          Some { name = Symbol.name symbol; slot = known.type_of symbol }
      | (Type | Function | Variable | Constant), _, _ -> None)

let rec in_module_types known ~path module_ =
  let slot_of ({ symbol; kind; _ } : Modules.entity) =
    match kind with
    | Type -> Some (known.type_of symbol)
    | Function | Variable | Constant ->
        known.value symbol |> Option.and_then Value.ty |> Option.map Ty.mutable_
  in
  Modules.known_module_types module_
  |> List.concat_map (fun (name, module_type) ->
      let name = String.concat "::" (path @ [ name ]) in
      (Modules.pair_with ~loaded:known.loaded module_type module_type
      |> List.concat_map (fun ({ declared; _ } : Modules.paired) ->
          Modules.entities declared |> List.filter_map slot_of)
      |> List.map (fun slot -> { name; slot }))
      @ in_module_types known ~path:[ name ] module_type)

let is_of ~loaded symbol ({ given; _ } : Modules.argument) =
  match
    ( Symbol.Owner.path (Symbol.owner symbol),
      Symbol.Owner.path (Modules.owner (Modules.Loaded.at given loaded)) )
  with
  | name :: _, [ parameter ] -> String.equal name parameter
  | _ -> false

let check known ~inherited
    ({ arguments; declared; shown; at = _ } : Modules.functor_definition) =
  let loaded = known.loaded in
  let pairs =
    List.concat_map
      (fun ({ parameter; given; _ } : Modules.argument) ->
        Modules.pair_with ~loaded (Modules.Loaded.at given loaded) parameter)
      arguments
  in
  let of_definition = known.types_of_definition pairs in
  let reported = ref Symbol.Set.empty in
  let diagnostics = ref [] in
  let missing inherited symbol =
    if not (Symbol.Set.mem symbol !reported) then (
      reported := Symbol.Set.add symbol !reported;
      match List.find_opt (is_of ~loaded symbol) arguments with
      | None -> failwith "a type of a parameter that the functor has not"
      | Some { parameter; at; _ } ->
          let parameter =
            Symbol.Owner.path (Modules.owner parameter) |> String.concat "::"
          in
          diagnostics :=
            not_asked_for ~parameter ~inherited symbol at :: !diagnostics)
  in
  inherited_types known ~declared ~inherited ~shown
  @ in_module_types known ~path:[] declared
  |> List.iter (fun { name; slot } ->
      iter_missing known ~of_definition ~missing:(missing name) slot);
  List.rev !diagnostics
