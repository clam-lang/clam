open Module_contents
open Ast
open Errors

type 'found looked_up = {
  found : ('found option, Source.Diagnostic.t) result;
  last : Token.t option;
  modules : (Token.t * module_) list;
  first_found_in : t option;
}

(* What to say of a name that is in none of these modules. *)
let explained ~otherwise name (token : Token.t) modules =
  match
    List.find_map (fun m -> Names.find_opt name m.unusable_macros) modules
  with
  | Some reason -> unusable_macro name reason token.span
  | None -> otherwise

(* [Unknown] has been reported where it is declared. *)
let of_entry (token : Token.t) = function
  | Known found -> Ok (Some found)
  | Unknown -> Ok None
  | Unusable reason -> Error (unusable reason token.span)

let entry_or_missing token missing = function
  | Some entry -> of_entry token entry
  | None -> Error missing

(* What the last name of a path is, in the module the rest of it names, with
   each module that the path goes through, the last first. [member] and
   [through] take turns, one name each. For `draw::shape::Point`, once `draw` is
   found:

     member draw   `shape`    there is more, so find_module "shape" in draw
     through       `::`       that is a module, so go on in it, with shape
     member shape  `Point`    the last name, so [last] says what it is

   [last] is what differs between a path to an entity, to a tag, to a module and
   to a module type. *)
let rec member ~loaded module_ ~module_name ~last ~along ~first_found_in
    (token : Token.t) rest =
  match (Token.name token, rest) with
  | None, _ -> { found = Ok None; last = None; modules = along; first_found_in }
  | Some name, [] ->
      {
        found = last module_ ~module_name token name;
        last = Some token;
        modules = along;
        first_found_in;
      }
  | Some name, next :: rest ->
      find_module ~loaded name module_
      |> through ~loaded name token ~last ~along ~first_found_in next rest
           ~missing:(no_module_in name token.span ~module_name)

and through ~loaded module_name (token : Token.t) ~last ~along ~first_found_in
    next rest ~missing = function
  | Some (Known (Plain inside as found)) ->
      member ~loaded inside ~module_name ~last ~along:((token, found) :: along)
        ~first_found_in next rest
  | Some (Known (Functor _ as found)) ->
      {
        found = Error (functor_not_applied module_name token.span);
        last = None;
        modules = (token, found) :: along;
        first_found_in;
      }
  | Some Unknown ->
      { found = Ok None; last = None; modules = along; first_found_in }
  | Some (Unusable reason) ->
      {
        found = Error (unusable reason token.span);
        last = None;
        modules = along;
        first_found_in;
      }
  | None ->
      { found = Error missing; last = None; modules = along; first_found_in }

(* What a name is found as at the top of a module, and the module that has it
   among its names: the module itself, or the one that a `using` takes it from.
   That is [None] where the name is ambiguous, or the module of the `using` was
   reported. *)
type 'entry at_top = {
  entry : ('entry entry, Source.Diagnostic.t) result;
  found_in : t option;
}

(* The first module that is opened whole and has the name gives the module that
   has it, as the others have the same thing. *)
let in_opened ~loaded find ~same ~either (token : Token.t) name used =
  let candidates =
    used.opened
    |> List.filter_map (fun { path; source } ->
        source.contents
        |> Option.and_then (fun place ->
            let m = Loaded.at place loaded in
            find name { m with other_names = Not_declared }
            |> Option.map (fun entry -> (path, entry, Some m))))
  in
  match candidates with
  | [] -> None
  | (path, entry, found_in) :: rest -> (
      match
        List.find_opt (fun (_, other, _) -> not (same entry other)) rest
      with
      | None ->
          let either entry (_, other, _) = either entry other in
          Some { entry = Ok (List.fold ~init:entry either rest); found_in }
      | Some (other, _, _) ->
          Some
            {
              entry = Error (ambiguous name token.span path other);
              found_in = None;
            })

(* A name that a `using` gives hides those of a whole module. *)
let used_entry ~loaded named find ~same ~either token name used =
  match named used with
  | Some { entry; source; _ } ->
      let found_in =
        Option.map (fun place -> Loaded.at place loaded) source.contents
      in
      Some { entry = Ok entry; found_in }
  | None -> in_opened ~loaded find ~same ~either token name used

let used_entity ~loaded module_id token name =
  used_entry ~loaded
    (fun used -> Names.find_opt name used.named_entities)
    find ~same:same_entity
    ~either:(entity_of_another_file module_id)
    token name

let used_module ~loaded module_id token name =
  used_entry ~loaded
    (fun used ->
      Names.find_opt name used.named_modules
      |> Option.map (fun (named : _ named) ->
          { named with entry = entry_at ~loaded named.entry }))
    (find_module ~loaded) ~same:same_module
    ~either:(module_of_another_file module_id)
    token name

let used_module_type ~loaded token name =
  used_entry ~loaded
    (fun used -> Names.find_opt name used.named_module_types)
    find_module_type ~same:same_module_type ~either:Fun.const token name

let rec opened { used; around; _ } =
  used.opened @ Option.fold ~none:[] ~some:opened around

let contents_of ~loaded (source : source) =
  Option.map (fun place -> Loaded.at place loaded) source.contents

let could_have_any_name = function
  | None | Some { other_names = Not_known; _ } -> true
  | Some { other_names = Not_declared; _ } -> false

(* A module that was not found could have had any name. *)
let missing ~loaded module_ diagnostic =
  if
    List.exists
      (fun { source; _ } -> could_have_any_name (contents_of ~loaded source))
      (opened module_)
  then Ok None
  else Error diagnostic

(* What the module declares hides what its `using`s bring in, and both hide what
   is around it. In

     type Id = int;
     module type Outer {
         type Key;
         module type Inner { type Item; void put(Item* item, Key* key, Id id); }
     }

   the names in `Inner` are looked up in `Inner`, then in `Outer`, which is
   [around] it, and then in the file, which is [around] `Outer`.

   [own] finds a name among what a module declares, and [in_used] among what its
   `using`s bring in. They are for an entity, a module or a module type. *)
let rec at_top ~own ~in_used module_ =
  match own module_ with
  | Some entry -> Some { entry = Ok entry; found_in = Some module_ }
  | None -> (
      match in_used module_.used with
      | Some found -> Some found
      | None -> Option.and_then (at_top ~own ~in_used) module_.around)

(* What [at_top] found, with the module that has it, or the error. *)
let known_at_top ~loaded token module_ ~otherwise = function
  | Some { entry = Ok entry; found_in } -> (of_entry token entry, found_in)
  | Some { entry = Error diagnostic; found_in } -> (Error diagnostic, found_in)
  | None -> (missing ~loaded module_ otherwise, None)

let module_at_top ~loaded module_ (token : Token.t) name =
  at_top module_ ~own:(find_module ~loaded name)
    ~in_used:(used_module ~loaded module_.id token name)
  |> known_at_top ~loaded token module_ ~otherwise:(no_module name token.span)

let module_type_at_top ~loaded module_ (token : Token.t) name =
  at_top module_ ~own:(find_module_type name)
    ~in_used:(used_module_type ~loaded token name)
  |> known_at_top ~loaded token module_
       ~otherwise:(no_module_type name token.span)

let entity_at_top ~loaded module_ (token : Token.t) name =
  let found =
    at_top module_ ~own:(find name)
      ~in_used:(used_entity ~loaded module_.id token name)
  in
  let entry =
    match (found, Prelude.find name) with
    | Some { entry = Ok entry; _ }, _ -> of_entry token entry
    | Some { entry = Error diagnostic; _ }, _ -> Error diagnostic
    | None, Some symbol ->
        Ok
          (Some
             {
               symbol;
               kind = Type;
               completeness = Defined;
               sameness = Same_symbol;
               deprecated = None;
             })
    | None, None ->
        List.filter_map
          (fun { source; _ } -> contents_of ~loaded source)
          (opened module_)
        |> explained name token ~otherwise:(not_declared name token.span)
        |> missing ~loaded module_
  in
  (entry, None)

let nothing =
  { found = Ok None; last = None; modules = []; first_found_in = None }

let from_top ~loaded module_ (first : Token.t) name ~last next rest =
  match module_at_top ~loaded module_ first name with
  | Ok (Some (Functor _ as found)), first_found_in ->
      {
        found = Error (functor_not_applied name first.span);
        last = None;
        modules = [ (first, found) ];
        first_found_in;
      }
  | Ok (Some (Plain m as found)), first_found_in ->
      member ~loaded m ~module_name:name ~last
        ~along:[ (first, found) ]
        ~first_found_in next rest
  | Ok None, _ -> nothing
  | Error diagnostic, first_found_in ->
      { found = Error diagnostic; last = None; modules = []; first_found_in }

let entity module_ ~module_name (token : Token.t) name =
  find name module_
  |> entry_or_missing token
       (explained name token [ module_ ]
          ~otherwise:(not_in_module name token.span ~module_name))

(* What a path stands for, with the modules along it, the last first. [alone]
   looks up a path of one name, as `area`, and [last] the last name of a longer
   one, as `area` in `shape::area`. *)
let along ~loaded segments module_ ~alone ~last =
  match segments with
  | [] -> nothing
  | first :: rest -> (
      match (Token.name first, rest) with
      | None, _ -> nothing
      | Some name, [] ->
          let found, first_found_in = alone module_ first name in
          { found; last = Some first; modules = []; first_found_in }
      | Some name, next :: rest ->
          from_top ~loaded module_ first name ~last next rest)

let lookup ~loaded path module_ =
  along ~loaded (Path.segments path) module_ ~alone:(entity_at_top ~loaded)
    ~last:entity

(* The module that the name of a module is found in by [at_top], and the module
   that a path with this name starts at. If a `using` brings the name in, that is
   where the path of the `using` starts. The last `using` counts, as the last
   `open` in OCaml. *)
let rec scope_of_module ~loaded name module_ =
  let opened { source; _ } =
    contents_of ~loaded source
    |> Option.and_then (find_module ~loaded name)
    |> Option.map (fun _ -> source)
  in
  match
    ( find_module ~loaded name module_,
      Names.find_opt name module_.used.named_modules )
  with
  | Some entry, _ ->
      let start =
        match entry with
        | Known (Plain start) -> Some (place ~loaded start)
        | Known (Functor _) | Unknown | Unusable _ -> None
      in
      Some { contents = Some (Here module_); start }
  | None, Some { source; _ } -> Some source
  | None, None -> (
      match List.rev module_.used.opened |> List.find_map opened with
      | Some source -> Some source
      | None -> Option.and_then (scope_of_module ~loaded name) module_.around)

let first_scope ~loaded segments module_ =
  match segments with
  | [] -> None
  | first :: _ ->
      Token.name first
      |> Option.and_then (fun name -> scope_of_module ~loaded name module_)

let start ~loaded segments module_ =
  first_scope ~loaded segments module_
  |> Option.and_then (fun { start; _ } -> start)

let starts_at_parameter ~loaded segments module_ =
  match start ~loaded segments module_ with
  | Some
      (Here
         { bodies = Instance { owner = Parameter { path = [ _ ]; _ }; _ }; _ })
    ->
      true
  | Some
      (Here { bodies = Instance _ | Of_file | Written_in _ | Module_body _; _ })
  | Some (File _ | Headers _)
  | None ->
      false

let is_declared_there ~loaded segments module_ =
  let rec follow container = function
    | [] -> false
    | [ last ] ->
        Token.name last
        |> Option.exists (fun name ->
            String.Set.mem name container.undefined_modules)
    | next :: rest -> (
        match
          Token.name next
          |> Option.and_then (fun name -> find_module ~loaded name container)
        with
        | Some (Known (Plain inside)) -> follow inside rest
        | Some (Known (Functor _) | Unknown | Unusable _) | None -> false)
  in
  match first_scope ~loaded segments module_ with
  | Some { contents = Some container; _ } ->
      follow (Loaded.at container loaded) segments
  | Some { contents = None; _ } | None -> false

let tag written module_ ~module_name (token : Token.t) name =
  match Names.find_opt name module_.tags with
  | Some { kind; entry } when kind = written -> of_entry token entry
  | Some { kind = declared; _ } ->
      Error (tag_kind_differs name token.span ~written ~declared)
  | None when could_have_any_name (Some module_) -> Ok None
  | None ->
      let is_name = Option.is_some (find name module_) in
      Error (no_tag written name token.span ~module_name ~is_name)

(* The parser reports one with no module. *)
let lookup_tag ~loaded node module_ =
  let segments = Ty_tag.path node |> Option.fold ~none:[] ~some:Path.segments in
  let alone _ _ _ = (Ok None, None) in
  match Ty_tag.kind node with
  | Some written -> along ~loaded segments module_ ~alone ~last:(tag written)
  | None -> nothing

(* The paths in [using]s, aliases and module types *)

let nested find ~missing module_ ~module_name (token : Token.t) name =
  find name module_
  |> entry_or_missing token (missing name token.span ~module_name)

let nested_module ~loaded = nested (find_module ~loaded) ~missing:no_module_in
let nested_module_type = nested find_module_type ~missing:no_module_type_in

(* What a name can be found as: a module, or a module type. *)
type namespace = {
  first_named : First_named.t -> First_named.given Names.t;
  declared : string -> t -> bool;  (** by the module itself *)
  named : string -> used -> bool;  (** by a `using` of the name *)
}

let modules =
  {
    first_named = (fun first_named -> first_named.for_modules);
    declared = (fun name m -> Names.mem name m.modules);
    named = (fun name used -> Names.mem name used.named_modules);
  }

let module_types =
  {
    first_named = (fun first_named -> first_named.for_module_types);
    declared = (fun name m -> Names.mem name m.module_types);
    named = (fun name used -> Names.mem name used.named_module_types);
  }

let has_name namespace name m =
  namespace.declared name m || namespace.named name m.used

(* A module that was reported could have had any name. *)
let opens_name ~loaded namespace name m =
  List.exists
    (fun { source; _ } ->
      let contents = contents_of ~loaded source in
      could_have_any_name contents
      || Option.exists (namespace.declared name) contents)
    m.used.opened

(* The error for a name that the file gives only further down:

     module v = vec;                  error: `vec` is used before it is defined
     module vec = #include "vec";

   It is an error too if there is a `vec` in a module that is opened whole
   above. `vec` would be that one here, and the one below in the rest of the
   file.

   The name is looked for as [at_top] does it, from the inside out. So a name
   that the file gives further down is no error where a module type or a functor
   has it from a module that it opens:

     module pick(elem : Ord) {
         using module lib;
         module y = inner;                `lib::inner`
     }
     module inner = #include "other"; *)
let rec declared_below ~loaded namespace (token : Token.t) name
    ~(first_named : First_named.t) m =
  match Names.find_opt name (namespace.first_named first_named) with
  | Some { by; at } ->
      if
        Source.Offset.compare at.start token.span.start > 0
        && not (has_name namespace name m)
      then Some (used_before_defined name token.span ~of_:by ~defined:at)
      else None
  | None when has_name namespace name m || opens_name ~loaded namespace name m
    ->
      None
  | None -> (
      match (first_named.around, m.around) with
      | Some first_named, Some around ->
          declared_below ~loaded namespace token name ~first_named around
      | None, None -> None
      | Some _, None | None, Some _ ->
          failwith "a module and its names are not in as many scopes")

let below ~loaded namespace (token : Token.t) ~first_named m =
  Token.name token
  |> Option.and_then (fun name ->
      declared_below ~loaded namespace token name ~first_named m)

let module_below ~loaded = below ~loaded modules
let module_type_below ~loaded = below ~loaded module_types

let unless_below below lookup =
  match below with
  | Some diagnostic ->
      {
        found = Error diagnostic;
        last = None;
        modules = [];
        first_found_in = None;
      }
  | None -> lookup ()

(* The module or functor a path stands for, with what has been read of the file so
   far. *)
let module_of_path ~loaded ~first_named segments module_ =
  let below =
    match segments with
    | [] -> None
    | first :: _ -> module_below ~loaded first ~first_named module_
  in
  unless_below below @@ fun () ->
  along ~loaded segments module_ ~alone:(module_at_top ~loaded)
    ~last:(nested_module ~loaded)

(* [last] is the last name of the path to [found]. *)
let plain_module (last : Token.t) found =
  match (found, Token.name last) with
  | Ok (Some (Plain module_)), _ -> Ok (Some module_)
  | Ok (Some (Functor _)), Some name ->
      Error (functor_not_applied name last.span)
  | Ok (Some (Functor _)), None | Ok None, _ -> Ok None
  | Error diagnostic, _ -> Error diagnostic

let module_type_of_path ~loaded ~first_named segments module_ =
  let below =
    match segments with
    | [] -> None
    | [ only ] -> module_type_below ~loaded only ~first_named module_
    | first :: _ :: _ -> module_below ~loaded first ~first_named module_
  in
  unless_below below @@ fun () ->
  along ~loaded segments module_
    ~alone:(module_type_at_top ~loaded)
    ~last:nested_module_type
