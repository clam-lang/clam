open Core
module Realized = Realized
module Instance = Instance
module Body_id = Symbol.Body_id

type error = Lookup.error =
  | Defined_as_itself of Symbol.Module_id.t * string list
  | Type_defined_as_itself of Symbol.t
  | Argument_defined_as_itself of Symbol.Application.argument
  | Not_available of Symbol.Module_id.t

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
  let adt id =
    match (Body_id.application id, Body_id.Map.find_opt id core.adts) with
    | None, Some adt -> Some (Core_map.adt mapper adt)
    | Some _, _ | None, None -> Lookup.adt lookup id
  in
  Real_core.make
    { mapper; global = Lookup.global lookup; adt; definition = Fun.id }
    core

type monomorphised = {
  program : Core.t;
  instances : Instance.t list;
  known_abstract_types : Symbol.Instance_id.t -> Instance.abstract_type list;
}

let instance lookup ({ applications; _ } : Realized.t) ~body_of instance_id =
  let application = Symbol.Instance_id.Map.find instance_id applications in
  match body_of application.application_id.functor_ with
  | Some body -> Instance.make lookup instance_id application body
  | None ->
      let { Symbol.Application.module_id; _ } =
        application.application_id.functor_
      in
      raise (Lookup.Failed (Not_available module_id))

(* The names of [own] are followed first, so that a module which is defined as
   itself is an error also if nothing uses it. *)
let run realized ~implementation ~own ~body_of ~applications program =
  match
    let lookup = Lookup.create realized ~implementation ~own in
    Lookup.follow_all_of lookup own;
    {
      program = core lookup program;
      instances = List.map (instance lookup realized ~body_of) applications;
      known_abstract_types =
        (fun instance_id ->
          Lookup.application lookup instance_id
          |> Option.fold ~none:[] ~some:(Instance.known_abstract_types lookup));
    }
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
    imports = all (fun core -> core.imports) |> Real_core.once;
    headers = all (fun core -> core.headers);
    variables = all (fun core -> core.variables);
    functions = all (fun core -> core.functions);
  }
