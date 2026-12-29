open Core
module Realized = Realized
module Body_id = Symbol.Body_id

type error = Lookup.error =
  | Defined_as_itself of Symbol.Module_id.t * string list
  | Type_defined_as_itself of Symbol.t
  | Not_available of Symbol.Module_id.t

type t = {
  lookup : Lookup.t;
  mutable adts_used : Body_id.Set.t;
      (** the structs that the types in the Core turned out to be *)
}

(* That of [lookup], which also calls [note] with each struct that it puts
   somewhere. What [abstract] finds has its structs in it already, so it is only
   gone through for them. *)
let mapper_noting t note : Core_map.mapper =
  let real = Lookup.mapper t.lookup in
  let body id =
    let id = real.body id in
    note id;
    id
  in
  let noted = { real with abstract = (fun symbol -> Abstract symbol); body } in
  {
    real with
    abstract = (fun symbol -> Core_map.ty noted (real.abstract symbol));
    body;
  }

let mapper t =
  mapper_noting t (fun id -> t.adts_used <- Body_id.Set.add id t.adts_used)

let adt_with_bodies t adt =
  let bodies = ref Body_id.Set.empty in
  let note id = bodies := Body_id.Set.add id !bodies in
  let adt = Core_map.adt (mapper_noting t note) adt in
  (adt, !bodies)

(* The structs that the module uses, and those that are in them:

     type Point = struct { int x; int y; };
     type Line = struct { Point from; Point to; };
     type Unused = struct { long z; };

   A module with a `Line` in one of its functions gets `Line` and `Point`. If it
   got `Unused` as well, it would be compiled again when that changes.

   [seen] is what the module knew before this phase. If `lib.clmi` has
   `module s : Shape;`, whoever uses `s::Point` gets `shape::Point` here, which
   can be new to it. One that is not found is a struct that a C header only
   declares. *)
let used_adts t ~seen =
  let find id =
    match Body_id.Map.find_opt id seen with
    | Some _ as adt -> adt
    | None -> Lookup.adt t.lookup id
  in
  let rec add id adts =
    if Body_id.Map.mem id adts then adts
    else
      match find id with
      | None -> adts
      | Some adt ->
          let adt, inside = adt_with_bodies t adt in
          Body_id.Map.add id adt adts |> Body_id.Set.fold add inside
  in
  Body_id.Set.fold add t.adts_used Body_id.Map.empty

(* The declarations that are still needed. Of `shape`, from which both `s` and
   `t` are made, and a `puts` of a header:

     import s::sum               shape::sum       kept
     import t::sum               shape::sum       there already
     import shape::sum           shape::sum       there already
     import s::puts              header::puts     the header declares it

   A [C_symbol] can be there twice, and with two types if one of them has an
   abstract type in it. Two modules that declare the same `extern` function give
   that without [Mono] too, and the C backend names them. *)
let imports t imports =
  let add (declared, imports) import =
    match Core_type.imported import with
    | Native symbol when Symbol.Set.mem symbol declared -> (declared, imports)
    | Native symbol -> (Symbol.Set.add symbol declared, import :: imports)
    | C_symbol _ -> (declared, import :: imports)
    | Header_function _ | Header_variable _ | Header_macro _ ->
        (declared, imports)
  in
  let _, imports =
    List.map (Core_map.import (mapper t)) imports
    |> List.fold ~init:(Symbol.Set.empty, []) add
  in
  List.rev imports

let header t import =
  match Core_type.imported import with
  | Native symbol ->
      let _, header = Lookup.global t.lookup symbol in
      header
  | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ -> None

(* Say [main] has

     module s : Shape = shape;

     int main() {
         s::Point own = { 3, 4 };
         return s::sum(&own);
     }

   Its Core has the struct [s::Point], an import of [s::sum], and a [main] that
   uses both. [t] says that they are [shape::Point] and [shape::sum].

   - In [main], [mapper] puts those two wherever the others are used.
   - The import becomes one of [shape::sum]. If there is one already, only one
     is kept.
   - The struct [shape::Point] is kept, as [main] uses it now. [s::Point] is not,
     as nothing names it any more, and neither is any other that is not used.
   - If [shape::sum] was a function of a C header, there would be no import, and
     the header would be added. *)
let core t (core : Core.t) =
  let imports = imports t core.imports in
  let headers = core.headers @ List.filter_map (header t) core.imports in
  let variables = List.map (Core_map.variable (mapper t)) core.variables in
  let functions = List.map (Core_map.fn (mapper t)) core.functions in
  {
    core with
    adts = used_adts t ~seen:core.adts;
    imports;
    headers;
    variables;
    functions;
  }

(* The names of [own] are followed first, so that a module which is defined as
   itself is an error also if nothing uses it. *)
let run realized ~implementation ~own program =
  let lookup = Lookup.create realized ~implementation ~own in
  match
    Lookup.follow_all_of lookup own;
    core { lookup; adts_used = Body_id.Set.empty } program
  with
  | core -> Ok core
  | exception Lookup.Failed error -> Error error
