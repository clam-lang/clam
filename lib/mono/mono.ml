open Core
module Realized = Realized
module Instance = Instance
module Body_id = Symbol.Body_id

type error = Lookup.error =
  | Defined_as_itself of Symbol.Module_id.t * string list
  | Type_defined_as_itself of Symbol.t
  | Argument_defined_as_itself of Symbol.Application.argument
  | Not_available of Symbol.Module_id.t

(* The declarations that are still needed. Of `shape`, from which both `s` and
   `t` are made, and a `puts` of a header:

     import s::sum               shape::sum       kept
     import t::sum               shape::sum       there already
     import shape::sum           shape::sum       there already
     import s::puts              header::puts     the header declares it

   A [C_symbol] can be there twice, and with two types if one of them has an
   abstract type in it. Two modules that declare the same `extern` function give
   that without [Mono] too, and the C backend names them. *)
let once imports =
  let add (declared, imports) import =
    match Core_type.imported import with
    | Native symbol when Symbol.Set.mem symbol declared -> (declared, imports)
    | Native symbol -> (Symbol.Set.add symbol declared, import :: imports)
    | C_symbol _ -> (declared, import :: imports)
    | Header_function _ | Header_variable _ | Header_macro _ ->
        (declared, imports)
  in
  let _, imports = List.fold ~init:(Symbol.Set.empty, []) add imports in
  List.rev imports

let header lookup import =
  match Core_type.imported import with
  | Native symbol ->
      let _, header = Lookup.global lookup symbol in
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
   - A struct can be new to the module: with `module s : Shape;` in `lib.clmi`,
     whoever uses `s::Point` gets `shape::Point` here.
   - If [shape::sum] was a function of a C header, there would be no import, and
     the header would be added. *)
let core lookup (core : Core.t) =
  let mapper = Lookup.mapper lookup in
  let seen = Lookup.with_real_arguments lookup core.adts in
  let find id =
    (match Body_id.Map.find_opt id seen with
      | Some _ as adt -> adt
      | None -> Lookup.adt lookup id)
    |> Option.map (Core_map.adt mapper)
  in
  let real =
    {
      core with
      imports = List.map (Core_map.import mapper) core.imports |> once;
      headers = core.headers @ List.filter_map (header lookup) core.imports;
      variables = List.map (Core_map.variable mapper) core.variables;
      functions = List.map (Core_map.fn mapper) core.functions;
    }
  in
  { real with adts = Used_adts.in_core ~find real }

type monomorphised = { program : Core.t; instances : Core.t list }

(* [Lower] makes a variable for the elements of `char[] name = { 't', 'a' };`,
   which no name in the source stands for. An application has one of its own, so
   that is not in [realized]. *)
let with_definitions_of instances (realized : Realized.t) =
  let add made ({ variables; functions; _ } : Core.t) =
    List.map (fun ({ symbol; _ } : variable) -> symbol) variables
    @ List.map (fun ({ symbol; _ } : fn) -> symbol) functions
    |> List.fold ~init:made (fun made symbol -> Symbol.Set.add symbol made)
  in
  { realized with made = List.fold ~init:realized.made add instances }

(* The names of [own] are followed first, so that a module which is defined as
   itself is an error also if nothing uses it. *)
let run realized ~implementation ~own ~instances program =
  let known = with_definitions_of instances realized in
  let lookup = Lookup.create known ~implementation ~own in
  let core = core lookup in
  match
    Lookup.follow_all_of lookup own;
    { program = core program; instances = List.map core instances }
  with
  | monomorphised -> Ok monomorphised
  | exception Lookup.Failed error -> Error error

(* Each application has the structs and the imports that it needs, which others
   can have too. *)
let together file cores =
  let all part = List.concat_map part cores in
  let first _ a _ = Some a in
  {
    file;
    adts =
      List.fold ~init:Body_id.Map.empty
        (fun adts (core : Core.t) -> Body_id.Map.union first adts core.adts)
        cores;
    imports = all (fun core -> core.imports) |> once;
    headers = all (fun core -> core.headers);
    variables = all (fun core -> core.variables);
    functions = all (fun core -> core.functions);
  }
