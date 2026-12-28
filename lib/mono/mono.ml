open Core
module Realized = Realized
module Body_id = Symbol.Body_id

type error = Lookup.error =
  | Defined_as_itself of Symbol.Module_id.t * string list
  | Not_available of Symbol.Module_id.t

type t = {
  lookup : Lookup.t;
  mutable adts_used : Body_id.Set.t;
      (** the structs that the types in the Core turned out to be *)
}

(* That of [lookup], which also notes each struct that it puts somewhere. What
   [abstract] finds has its structs in it already, so it is only gone through for
   them. *)
let mapper t : Core_map.mapper =
  let real = Lookup.mapper t.lookup in
  let body id =
    let id = real.body id in
    t.adts_used <- Body_id.Set.add id t.adts_used;
    id
  in
  let noted = { real with abstract = (fun symbol -> Abstract symbol); body } in
  {
    real with
    abstract = (fun symbol -> Core_map.ty noted (real.abstract symbol));
    body;
  }

(* What stands for another one is left out, as nothing names it any more. *)
let own_adts t adts =
  adts
  |> Body_id.Map.filter (fun id _ -> not (Lookup.is_replaced t.lookup id))
  |> Body_id.Map.map (Core_map.adt (mapper t))

(* Adds the structs that the module uses now and did not see before, and then
   those that are in them. If `lib.clmi` has `module s : Shape;`, whoever uses
   `s::Point` gets `shape::Point` here. *)
let rec with_used_adts t adts =
  let missing =
    Body_id.Set.elements t.adts_used
    |> List.filter_map (fun id ->
        if Body_id.Map.mem id adts then None else Lookup.adt t.lookup id)
  in
  match missing with
  | [] -> adts
  | _ :: _ ->
      missing
      |> List.fold ~init:adts (fun adts (missing : adt) ->
          Body_id.Map.add missing.id (Core_map.adt (mapper t) missing) adts)
      |> with_used_adts t

let global_of_import = function
  | Import_function (global, _) | Import_variable (global, _) -> global

(* The declarations that are still needed. Of `shape`, from which both `s` and
   `t` are made, and a `puts` of a header:

     import s::sum               shape::sum       kept
     import t::sum               shape::sum       there already
     import shape::sum           shape::sum       there already
     import s::puts              header::puts     the header declares it

   A [C_symbol] can be there twice, which C allows. Two modules that declare the
   same `extern` function give that without [Mono] too. *)
let imports t imports =
  let add (declared, imports) import =
    match global_of_import import with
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
  match global_of_import import with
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
   - The struct [s::Point] is dropped, as nothing names it any more. That of
     [shape::Point] is added if [main] did not have it.
   - If [shape::sum] was a function of a C header, there would be no import, and
     the header would be added. *)
let core t (core : Core.t) =
  let adts = own_adts t core.adts in
  let imports = imports t core.imports in
  let headers = core.headers @ List.filter_map (header t) core.imports in
  let variables = List.map (Core_map.variable (mapper t)) core.variables in
  let functions = List.map (Core_map.fn (mapper t)) core.functions in
  {
    core with
    adts = with_used_adts t adts;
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
