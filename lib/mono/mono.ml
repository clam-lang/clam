open Core
module Symbols = Symbol.Map
module Body_id = Symbol.Body_id

type realized = {
  type_of : Core.ty Symbols.t;
  body_of : Body_id.t Body_id.Map.t;
  global_of : real_global Symbols.t;
}

and real_global =
  | Clam_symbol of Symbol.t
  | C_global of { global : Core.global; header : C_include.entity option }

(* [body] and [resolved] follow the table to its end. With `t` made from `s` and
   `s` from `shape`:

     resolved t::sum
       Clam_symbol s::sum         there is more
       resolved s::sum
         Clam_symbol shape::sum   there is more
         resolved shape::sum
           nothing in the table   Native shape::sum, with no header

   If `shape` has `sum` from a C header, [s::sum] is a [C_global] in the table,
   with the name in C and the header. The way ends there. *)
let rec body t id =
  match Body_id.Map.find_opt id t.body_of with
  | Some other -> body t other
  | None -> id

let rec resolved t symbol =
  match Symbols.find_opt symbol t.global_of with
  | Some (Clam_symbol other) -> resolved t other
  | Some (C_global { global; header }) -> (global, header)
  | None -> (Native symbol, None)

let global t = function
  | Native symbol ->
      let global, _ = resolved t symbol in
      global
  | (C_symbol _ | Header_function _ | Header_variable _ | Header_macro _) as
    global ->
      global

(* [Core_map] does not go through what [abstract] gives it, so this does. Say
   `t::Item` is an `s::Item*`, and `s::Item` is an `int`:

     t::Item   ->   s::Item*   ->   int* *)
let rec mapper t : Core_map.mapper =
  let abstract symbol =
    match Symbols.find_opt symbol t.type_of with
    | Some ty -> Core_map.ty (mapper t) ty
    | None -> Abstract symbol
  in
  { abstract; body = body t; global = global t }

(* What stands for another one is left out, as nothing names it any more. The
   other one is there already: a module has every struct that it sees. *)
let adts t adts =
  adts
  |> Body_id.Map.filter (fun id _ -> not (Body_id.Map.mem id t.body_of))
  |> Body_id.Map.map (Core_map.adt (mapper t))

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
      let _, header = resolved t symbol in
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
     [shape::Point] is there already.
   - If [shape::sum] was a function of a C header, there would be no import, and
     the header would be added. *)
let run t (core : Core.t) =
  {
    core with
    adts = adts t core.adts;
    imports = imports t core.imports;
    headers = core.headers @ List.filter_map (header t) core.imports;
    variables = List.map (Core_map.variable (mapper t)) core.variables;
    functions = List.map (Core_map.fn (mapper t)) core.functions;
  }
