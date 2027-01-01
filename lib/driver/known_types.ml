module Module_id = Symbol.Module_id
module Body_id = Symbol.Body_id

type reach = {
  imports : C_headers.header_module list;
  includes : Module_id.t list;
}

type module_ = {
  own : Interface.t;
  reach : reach;
  without_body : Body_id.Set.t;
      (** the structs that an import that the module reaches names, and that no
          import that it reaches gives a body *)
}

type t = {
  prelude : Interface.t;
  mutable types : Interface.t;  (** of all that was added *)
  mutable imports : unit C_include.Map.t;  (** those added, by their headers *)
  mutable modules : module_ Module_id.Map.t;
  mutable gives_body : bool Body_id.Map.t Module_id.Map.t;
      (** whether a module reaches an import that gives the body of a struct,
          for those that were asked *)
}

let create ~prelude =
  {
    prelude;
    types = prelude;
    imports = C_include.Map.empty;
    modules = Module_id.Map.empty;
    gives_body = Module_id.Map.empty;
  }

let add_import t (import : C_headers.header_module) =
  if not (C_include.Map.mem import.headers t.imports) then begin
    t.imports <- C_include.Map.add import.headers () t.imports;
    t.types <- C_headers.join_types t.types import.types
  end

let module_of t id =
  match Module_id.Map.find_opt id t.modules with
  | Some module_ -> module_
  | None -> failwith "the types of a module that was not added"

let gives_body (import : C_headers.header_module) id =
  Body_id.Map.mem id import.types.structs

let rec reaches_body t { imports; includes } id =
  List.exists (fun import -> gives_body import id) imports
  || List.exists (fun module_id -> module_reaches_body t module_id id) includes

and module_reaches_body t module_id id =
  let asked () =
    Module_id.Map.find_opt module_id t.gives_body
    |> Option.value ~default:Body_id.Map.empty
  in
  match Body_id.Map.find_opt id (asked ()) with
  | Some gives -> gives
  | None ->
      let gives = reaches_body t (module_of t module_id).reach id in
      t.gives_body <-
        Module_id.Map.add module_id
          (Body_id.Map.add id gives (asked ()))
          t.gives_body;
      gives

(* The structs that [reach] names and gives no body, from those of its imports
   and of the modules that it includes. One that no import read so far gives is
   not given by any that [reach] reaches either, as those were all read before.
   That is so for a struct that no header defines. The others are looked for,
   which is seldom needed: a header has to name a struct that another one
   defines. *)
let without_body_in t ({ imports; includes } as reach) =
  let of_imports =
    List.fold ~init:Body_id.Set.empty
      (fun named (import : C_headers.header_module) ->
        Body_id.Set.union import.without_body named)
      imports
  in
  let named =
    List.fold ~init:of_imports
      (fun named id -> Body_id.Set.union (module_of t id).without_body named)
      includes
  in
  Body_id.Set.filter
    (fun id ->
      (not (Body_id.Map.mem id t.types.structs))
      || not (reaches_body t reach id))
    named

let add_module t id own reach =
  let without_body = without_body_in t reach in
  t.types <- Interface.union own t.types;
  t.modules <- Module_id.Map.add id { own; reach; without_body } t.modules

let without_bodies t without_body =
  let hidden =
    Body_id.Set.filter
      (fun id -> Body_id.Map.mem id t.types.structs)
      without_body
  in
  if Body_id.Set.is_empty hidden then t.types
  else
    {
      t.types with
      structs = Body_id.Set.fold Body_id.Map.remove hidden t.types.structs;
    }

let of_file t reach = without_bodies t (without_body_in t reach)
let of_module t id = without_bodies t (module_of t id).without_body

type walk = {
  modules_seen : Module_id.Set.t;
  imports_seen : unit C_include.Map.t;
  found : Interface.t;
}

(* [types] with each value as all imports together declare it: a function of a
   header has the `restrict` of all its declarations, also of those in imports
   that are not reached ([C_headers.join_types]). *)
let with_values_of_all t (types : Interface.t) =
  {
    types with
    values =
      Symbol.Map.mapi
        (fun symbol _ -> Symbol.Map.find symbol t.types.values)
        types.values;
  }

(* Each module and each import once, as one can be reached on many paths. *)
let walk t ~from =
  let add_import walk (import : C_headers.header_module) =
    if C_include.Map.mem import.headers walk.imports_seen then walk
    else
      {
        walk with
        imports_seen = C_include.Map.add import.headers () walk.imports_seen;
        found = Interface.union walk.found (with_values_of_all t import.types);
      }
  in
  let rec add walk { imports; includes } =
    List.fold
      ~init:(List.fold ~init:walk add_import imports)
      add_module includes
  and add_module walk id =
    if Module_id.Set.mem id walk.modules_seen then walk
    else
      let { own; reach; _ } = module_of t id in
      add
        {
          walk with
          modules_seen = Module_id.Set.add id walk.modules_seen;
          found = Interface.union own walk.found;
        }
        reach
  in
  let { found; _ } =
    add
      {
        modules_seen = Module_id.Set.empty;
        imports_seen = C_include.Map.empty;
        found = t.prelude;
      }
      from
  in
  found

let reached t reach = walk t ~from:reach
let reached_by_module t id = walk t ~from:{ imports = []; includes = [ id ] }
