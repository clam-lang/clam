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

(* An answer for a module and a key, found when it is first asked and kept. *)
module Asked (Keys : Map.S) : sig
  type 'a t

  val create : unit -> 'a t

  val find_or_add : 'a t -> Module_id.t -> Keys.key -> (unit -> 'a) -> 'a
  (** [find_or_add asked module_id key answer] is what [answer ()] gave when it
      was first asked for [module_id] and [key]. *)
end = struct
  type 'a t = 'a Keys.t Module_id.Map.t ref

  let create () = ref Module_id.Map.empty

  let find_or_add asked module_id key answer =
    let of_module () =
      Module_id.Map.find_opt module_id !asked
      |> Option.value ~default:Keys.empty
    in
    match Keys.find_opt key (of_module ()) with
    | Some found -> found
    | None ->
        let found = answer () in
        asked :=
          Module_id.Map.add module_id (Keys.add key found (of_module ())) !asked;
        found
end

module Asked_bodies = Asked (Body_id.Map)
module Asked_values = Asked (Symbol.Map)

type t = {
  prelude : Interface.t;
  mutable types : Interface.t;  (** of all that was added *)
  mutable imports : unit C_include.Map.t;  (** those added, by their headers *)
  mutable modules : module_ Module_id.Map.t;
  gives_body : bool Asked_bodies.t;
      (** whether a module reaches an import that gives the body of a struct *)
  mutable contested : Symbol.Set.t;
      (** the functions that two imports give another `restrict` on a parameter,
          or another parameter that is never null *)
  reached_value : Interface.value option Asked_values.t;
      (** a contested function as the imports that a module reaches give it, or
          [None] if none does *)
}

let create ~prelude =
  {
    prelude;
    types = prelude;
    imports = C_include.Map.empty;
    modules = Module_id.Map.empty;
    gives_body = Asked_bodies.create ();
    contested = Symbol.Set.empty;
    reached_value = Asked_values.create ();
  }

(* The functions of [import] that ask for other promises than the imports added
   before ([C_headers.promises_agree]), which [types] joins. One that two of those disagree on is in
   [contested] already. *)
let contested_by (types : Interface.t) (import : C_headers.header_module)
    contested =
  Symbol.Map.fold
    (fun symbol value contested ->
      match Symbol.Map.find_opt symbol types.values with
      | Some joined when not (C_headers.promises_agree joined value) ->
          Symbol.Set.add symbol contested
      | Some _ | None -> contested)
    import.types.values contested

let add_import t (import : C_headers.header_module) =
  if not (C_include.Map.mem import.headers t.imports) then begin
    t.imports <- C_include.Map.add import.headers () t.imports;
    t.contested <- contested_by t.types import t.contested;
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
  Asked_bodies.find_or_add t.gives_body module_id id (fun () ->
      reaches_body t (module_of t module_id).reach id)

(* [symbol] as the imports that [reach] reaches give it, joined, or [None] if
   none does. Each module that it includes is asked once for each symbol, as
   for the bodies of structs. *)
let rec value_in_reach t { imports; includes } symbol =
  let join joined (value : Interface.value) =
    Some
      (match joined with
      | Some joined -> C_headers.join_values joined value
      | None -> value)
  in
  let of_imports =
    List.fold ~init:None
      (fun joined (import : C_headers.header_module) ->
        match Symbol.Map.find_opt symbol import.types.values with
        | Some value -> join joined value
        | None -> joined)
      imports
  in
  List.fold ~init:of_imports
    (fun joined module_id ->
      match value_in_module t module_id symbol with
      | Some value -> join joined value
      | None -> joined)
    includes

and value_in_module t module_id symbol =
  Asked_values.find_or_add t.reached_value module_id symbol (fun () ->
      value_in_reach t (module_of t module_id).reach symbol)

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

let without_bodies without_body (types : Interface.t) =
  let hidden =
    Body_id.Set.filter (fun id -> Body_id.Map.mem id types.structs) without_body
  in
  if Body_id.Set.is_empty hidden then types
  else
    {
      types with
      structs = Body_id.Set.fold Body_id.Map.remove hidden types.structs;
    }

(* [t.types] with each contested function as [reached] gives it, if it gives
   one. *)
let with_reached_values t reached =
  Symbol.Set.fold
    (fun symbol (types : Interface.t) ->
      match reached symbol with
      | Some value ->
          { types with values = Symbol.Map.add symbol value types.values }
      | None -> types)
    t.contested t.types

let of_file t reach =
  with_reached_values t (value_in_reach t reach)
  |> without_bodies (without_body_in t reach)

let of_module t id =
  with_reached_values t (value_in_module t id)
  |> without_bodies (module_of t id).without_body

type walk = {
  modules_seen : Module_id.Set.t;
  imports_seen : unit C_include.Map.t;
  found : Interface.t;
}

(* Each module and each import once, as one can be reached on many paths. *)
let walk t ~from =
  let add_import walk (import : C_headers.header_module) =
    if C_include.Map.mem import.headers walk.imports_seen then walk
    else
      {
        walk with
        imports_seen = C_include.Map.add import.headers () walk.imports_seen;
        found = C_headers.join_types walk.found import.types;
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
