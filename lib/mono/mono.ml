open Core
module Realized = Realized
module Instance = Instance
module Body_id = Symbol.Body_id

type named_module = Lookup.named_module = {
  module_id : Symbol.Module_id.t;
  path : string list;
}

type hidden_types = Lookup.hidden_types =
  | Needed
  | Known_if of (Symbol.Module_id.t -> Realized.t option)
  | Left_abstract

type error = Lookup.error =
  | Defined_as_itself of { module_ : named_module; through : named_module list }
  | Type_defined_as_itself of { symbol : Symbol.t; through : Symbol.t list }
  | Not_available of Symbol.Module_id.t
  | Type_not_available of Symbol.t
  | Applied_in_own_body of {
      at : Symbol.Instance_id.t;
      circle : Symbol.Application.step list;
    }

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
  let own id =
    match Body_id.application id with
    | None ->
        Body_id.Map.find_opt id core.adts |> Option.map (Core_map.adt mapper)
    | Some _ -> None
  in
  Real_core.make
    {
      mapper;
      global = Lookup.global lookup;
      structs = Lookup.structs lookup ~own;
      definition = Fun.id;
    }
    core

type made = {
  written : Symbol.Instance_id.t;
  application_id : Symbol.Application.t;
  applied_by : Symbol.Application.user list;
  instance : Instance.t;
}

type monomorphised = {
  program : Core.t;
  made : made list;
  known_abstract_types : Symbol.Instance_id.t -> Instance.abstract_type list;
  real_import : Core.import -> Core.import;
}

type waiting = {
  written : Symbol.Instance_id.t;
  module_ : Lookup.made_module;
  applied_by : Symbol.Application.user list;
  around : Symbol.Application.Set.t;
}

(* Each application has the structs and the imports that it needs, which others
   can have too. *)
let together file cores =
  let all part = List.concat_map part cores in
  let structs part =
    List.fold ~init:Body_id.Map.empty
      (fun structs core ->
        Body_id.Map.union (fun _ a _ -> Some a) structs (part core))
      cores
  in
  let adts = structs (fun core -> core.adts) in
  {
    file;
    adts;
    declared =
      structs (fun core -> core.declared)
      |> Body_id.Map.filter (fun id _ -> not (Body_id.Map.mem id adts));
    imports = all (fun core -> core.imports) |> Real_core.once;
    headers = all (fun core -> core.headers);
    variables = all (fun core -> core.variables);
    functions = all (fun core -> core.functions);
  }

(* Makes the code of [waiting], and of each application in the body of a functor
   that is made there:

     module map(elem : Ord) {
         module keys = sorted(elem);
         module again = sorted(elem);
     }
     module a = map(int_ord);
     module b = map(int_ord);

     waiting                                       made
     a, b
     a::keys, a::again, b                          a
     a::again, b                                   a, a::keys

   This ends, as [Lookup.check_functors_end] has seen that no functor leads back to
   itself. If that is wrong, an application is [around] itself here. A functor can
   be: with `module step = c::next(elem);` in the body of `twice(c : Steps, elem :
   Any)`, a `twice(one, int_ord)` can be a part of `twice(two, int_ord)`.

   A functor that is defined as another one has [nothing] in its body but the
   application of that. For one of a parameter there is only what is given for it,
   which has the same application: it would be there twice. *)
let rec make_all lookup ~body_of ~nothing made = function
  | [] -> List.rev made
  | { written; module_; applied_by; around } :: waiting ->
      let ({ functor_; _ } as application_id : Symbol.Application.t) =
        Lookup.application_id module_
      in
      let has_body = Lookup.has_body lookup module_ in
      if has_body && Symbol.Application.Set.mem application_id around then
        failwith "an application that is a part of itself";
      let around =
        if has_body then Symbol.Application.Set.add application_id around
        else around
      in
      let inside =
        Lookup.modules_in_body lookup module_
        |> List.map (fun module_ ->
            {
              written;
              module_;
              applied_by =
                Option.to_list (Lookup.applied_by module_) @ applied_by;
              around;
            })
      in
      let body =
        if has_body then
          match body_of functor_ with
          | Some body -> body
          | None -> raise (Lookup.Failed (Not_available functor_.module_id))
        else nothing
      in
      let made =
        if Lookup.is_of_given_functor module_ then made
        else
          let instance = Instance.make lookup module_ body in
          { written; application_id; applied_by; instance } :: made
      in
      make_all lookup ~body_of ~nothing made (inside @ waiting)

(* The names of [own] are followed first, so that a module which is defined as
   itself is an error also if nothing uses it. *)
let monomorphise program ~own ~body_of ~applications lookup =
  Lookup.check_functors_end lookup own;
  Lookup.follow_all_of lookup own;
  let monomorphic = core lookup program in
  let made =
    applications
    |> List.map (fun written ->
        {
          written;
          module_ = Lookup.made_module lookup written;
          applied_by = [];
          around = Symbol.Application.Set.empty;
        })
    |> make_all lookup ~body_of ~nothing:(together program.file []) []
  in
  {
    program = monomorphic;
    made;
    known_abstract_types =
      (fun instance_id ->
        Lookup.application lookup instance_id
        |> Option.fold ~none:[] ~some:(Instance.known_abstract_types lookup));
    real_import = Core_map.import (Lookup.mapper lookup);
  }

let run (realized : Realized.t) ~hidden_types ~implementation ~own ~body_of
    ~applications program =
  match
    Lookup.create realized ~hidden_types ~implementation ~own
    |> monomorphise program ~own ~body_of ~applications
  with
  | monomorphised -> Ok monomorphised
  | exception Lookup.Failed error -> Error error
