type functor_place =
  | Written_at of { origin : Origin.t; start : Source.Offset.t }
  | Declared_in_instance of { index : int }
  | Declared_in_parameter of { index : int }

type functor_ = {
  module_id : Module_id.t;
  place : functor_place;
  name : string;
  in_modules : string list;
  written_in : written_in;
}

and written_in = File_top | Body_of of functor_ | Application of t

and identity =
  | File of Module_id.t
  | C_headers of Header_id.t list
  | Made_by of t
  | Module of { instance : Instance_id.t; written_in : written_in }
  | Parameter of Instance_id.t

and t = {
  incomparable : Incomparable.t;
  functor_ : functor_;
  arguments : argument list;
  digest : Digest.t;
  text_digest : Digest.t;
  depth : int;
  is_in_functor : bool;
  has_functor_of_parameter : bool;
}

and argument = { identity : identity; inside : segment list }
and segment = Name of string | Applied of t

type user = Body_of of functor_ | Definition_of of functor_
type step = { user : user; leads_to : functor_; given_to : functor_ option }

let functor_applied { functor_; _ } = functor_

let functor_of_user = function
  | Body_of functor_ | Definition_of functor_ -> functor_

let is_of_parameter { place; _ } =
  match place with
  | Declared_in_parameter _ -> true
  | Written_at _ | Declared_in_instance _ -> false

let compare_places a b =
  match (a, b) with
  | Written_at a, Written_at b -> (
      match Stdlib.compare a.origin b.origin with
      | 0 -> Source.Offset.compare a.start b.start
      | order -> order)
  | ( (Declared_in_instance { index = a } | Declared_in_parameter { index = a }),
      (Declared_in_instance { index = b } | Declared_in_parameter { index = b })
    ) ->
      Int.compare a b
  | Written_at _, (Declared_in_instance _ | Declared_in_parameter _) -> -1
  | (Declared_in_instance _ | Declared_in_parameter _), Written_at _ -> 1

let compare_functors a b =
  match Module_id.compare a.module_id b.module_id with
  | 0 -> compare_places a.place b.place
  | order -> order

let equal_functors a b = compare_functors a b = 0

module Ordered_functors = struct
  type t = functor_

  let compare = compare_functors
end

module Digests = Map.Make (Digest)
module Functor_map = Map.Make (Ordered_functors)
module Functor_set = Set.Make (Ordered_functors)

let rec compare_identities a b =
  match (a, b) with
  | File a, File b -> Module_id.compare a b
  | C_headers a, C_headers b -> List.compare Header_id.compare a b
  | Made_by a, Made_by b -> compare a b
  | Module a, Module b -> (
      match Instance_id.compare a.instance b.instance with
      | 0 -> compare_written_in a.written_in b.written_in
      | order -> order)
  | Parameter a, Parameter b -> Instance_id.compare a b
  | File _, (C_headers _ | Made_by _ | Module _ | Parameter _)
  | C_headers _, (Made_by _ | Module _ | Parameter _)
  | Made_by _, (Module _ | Parameter _)
  | Module _, Parameter _ ->
      -1
  | C_headers _, File _
  | Made_by _, (File _ | C_headers _)
  | Module _, (File _ | C_headers _ | Made_by _)
  | Parameter _, (File _ | C_headers _ | Made_by _ | Module _) ->
      1

and compare a b =
  if Digest.equal a.digest b.digest then 0
  else
    match compare_functors a.functor_ b.functor_ with
    | 0 -> (
        match
          compare_written_in a.functor_.written_in b.functor_.written_in
        with
        | 0 when a.depth <> b.depth -> Int.compare a.depth b.depth
        | 0 ->
            List.compare
              (fun a b -> compare_identities a.identity b.identity)
              a.arguments b.arguments
        | order -> order)
    | order -> order

(* The two are of one functor or one module, so what is around that is one functor
   too. *)
and compare_written_in a b =
  match (a, b) with
  | File_top, File_top | Body_of _, Body_of _ -> 0
  | Application a, Application b -> compare a b
  | File_top, (Body_of _ | Application _) | Body_of _, Application _ -> -1
  | Body_of _, File_top | Application _, (File_top | Body_of _) -> 1

let equal a b = compare a b = 0

module Ordered = struct
  type nonrec t = t

  let compare = compare
end

module Set = Set.Make (Ordered)
module Map = Map.Make (Ordered)

let functor_around { written_in; _ } =
  match written_in with
  | File_top -> None
  | Body_of functor_ | Application { functor_; _ } -> Some functor_

let rec functors_around functor_ =
  match functor_around functor_ with
  | None -> []
  | Some around -> around :: functors_around around

let path_in_body { in_modules; name; _ } = in_modules @ [ name ]

let path functor_ =
  functor_ :: functors_around functor_
  |> List.rev
  |> List.concat_map path_in_body

let is_in_functor t = t.is_in_functor
let has_functor_of_parameter t = t.has_functor_of_parameter

let is_in_body = function
  | File_top -> false
  | Body_of _ -> true
  | Application around -> is_in_functor around

let files_of { identity; _ } =
  match identity with
  | File module_id -> [ Named_file.Module module_id ]
  | Made_by { functor_; _ } -> [ Module functor_.module_id ]
  | Module { instance; _ } -> [ Module (Instance_id.module_id instance) ]
  | Parameter _ -> []
  | C_headers headers ->
      List.map (fun header -> Named_file.Header header) headers

(* An application this far inside others is written as `sorted(#5d41402a)`, if it
   has another one in it. Each can have two, so the text of all would be twice as
   long for each level. *)
let written_levels = 3

let rec text ~levels ~file_name { functor_; arguments; text_digest; depth; _ } =
  let arguments =
    if levels = 0 && depth > 0 then
      [ "#" ^ String.take 8 (Digest.to_hex text_digest) ]
    else
      List.map
        (text_of_argument ~levels:(max 0 (levels - 1)) ~file_name)
        arguments
  in
  Format.asprintf "%s(%s)"
    (String.concat "::"
       (around_text ~levels ~file_name functor_.written_in
       @ path_in_body functor_))
    (String.concat ", " arguments)

and around_text ~levels ~file_name = function
  | File_top -> []
  | Body_of around -> path around
  | Application around ->
      [ text ~levels:(max 0 (levels - 1)) ~file_name around ]

and text_of_argument ~levels ~file_name ({ identity; inside } as argument) =
  let around =
    match identity with
    | Module { written_in; _ } -> around_text ~levels ~file_name written_in
    | Made_by application -> [ text ~levels ~file_name application ]
    | File _ | C_headers _ | Parameter _ -> []
  in
  let inside = around @ List.map (text_of_segment ~levels ~file_name) inside in
  match files_of argument with
  | [] -> String.concat "::" inside
  | files ->
      (List.map file_name files |> String.concat ", ") :: inside
      |> String.concat "::"

and text_of_segment ~levels ~file_name = function
  | Name name -> name
  | Applied application -> text ~levels ~file_name application

let argument_text = text_of_argument ~levels:written_levels
let segment_text = text_of_segment ~levels:written_levels

(* What an application is made from as a text, for [digest] and [text_digest]. An
   application in it is there by its own digest, so the text of one is short
   however many are in it. *)

(* Texts that are put together so that no two lists give the same. *)
let join parts =
  List.concat_map
    (fun part -> [ string_of_int (String.length part); ":"; part ])
    parts
  |> String.concat ""

let rec instance_parts instance =
  match Instance_id.application_that_made instance with
  | Some { made; in_body } ->
      [ "in"; join (instance_parts made); join (instance_parts in_body) ]
  | None ->
      [
        Module_id.text (Instance_id.module_id instance);
        string_of_int (Instance_id.index instance);
      ]

let place_parts = function
  | Written_at { origin = Interface; start } ->
      [ "interface"; string_of_int (Source.Offset.to_int start) ]
  | Written_at { origin = Implementation; start } ->
      [ "implementation"; string_of_int (Source.Offset.to_int start) ]
  | Declared_in_instance { index } | Declared_in_parameter { index } ->
      [ "declared"; string_of_int index ]

(* Of a [Body_of] the functor is left out, as [compare_written_in] says. *)
let written_in_parts = function
  | File_top -> [ "top" ]
  | Body_of _ -> [ "body" ]
  | Application around -> [ "application"; around.digest ]

let identity_parts = function
  | File module_id -> [ "file"; Module_id.text module_id ]
  | C_headers headers ->
      "headers"
      :: List.map (fun header -> Path.to_string (Header_id.file header)) headers
  | Made_by application -> [ "made"; application.digest ]
  | Module { instance; written_in } ->
      ("module" :: instance_parts instance) @ written_in_parts written_in
  | Parameter instance -> "parameter" :: instance_parts instance

let digest_of functor_ arguments =
  (Module_id.text functor_.module_id :: place_parts functor_.place)
  @ written_in_parts functor_.written_in
  @ List.map (fun { identity; _ } -> join (identity_parts identity)) arguments
  |> join |> Digest.string

let identity_text ({ identity; inside } as argument) =
  match identity with
  | File module_id -> Format.asprintf "file %s" (Module_id.text module_id)
  | C_headers headers ->
      List.map Header_id.text headers
      |> String.concat "\n"
      |> Format.asprintf "headers %s"
  | Made_by { functor_; text_digest; _ } ->
      Format.asprintf "what %s of %s makes, by %s"
        (path functor_ |> String.concat "::")
        (Module_id.text functor_.module_id)
        (Digest.to_hex text_digest)
  | Module { instance; written_in = Application around } ->
      Format.asprintf "module %s in %s, by %s of %s"
        (List.map (segment_text ~file_name:Named_file.name) inside
        |> String.concat "::")
        (Instance_id.module_id instance |> Module_id.text)
        (path around.functor_ |> String.concat "::")
        (Digest.to_hex around.text_digest)
  | Module { instance; written_in = File_top | Body_of _ } | Parameter instance
    ->
      Instance_id.module_id instance
      |> Module_id.text
      |> Format.asprintf "module %s in %s"
           (argument_text ~file_name:Named_file.name argument)

let text_of_arguments functor_ arguments =
  let around =
    match functor_.written_in with
    | File_top -> []
    | Body_of around -> [ String.concat "::" (path around) ]
    | Application around ->
        [
          Format.asprintf "in %s\n%s"
            (String.concat "::" (path_in_body around.functor_))
            (Digest.to_hex around.text_digest);
        ]
  in
  around @ List.map identity_text arguments |> String.concat "\n"

let applications_in functor_ arguments =
  let around = function
    | File_top | Body_of _ -> []
    | Application around -> [ around ]
  in
  around functor_.written_in
  @ List.concat_map
      (fun { identity; _ } ->
        match identity with
        | Made_by application -> [ application ]
        | Module { written_in; _ } -> around written_in
        | File _ | C_headers _ | Parameter _ -> [])
      arguments

let make functor_ arguments =
  let inside = applications_in functor_ arguments in
  {
    functor_;
    arguments;
    incomparable = Incomparable.make ();
    digest = digest_of functor_ arguments;
    text_digest = text_of_arguments functor_ arguments |> Digest.string;
    depth = List.fold ~init:0 (fun depth t -> max depth (t.depth + 1)) inside;
    is_in_functor =
      is_in_body functor_.written_in
      || List.exists
           (fun { identity; _ } ->
             match identity with
             | Parameter _ | Module { written_in = Body_of _; _ } -> true
             | File _ | C_headers _ | Made_by _ | Module _ -> false)
           arguments
      || List.exists is_in_functor inside;
    has_functor_of_parameter =
      is_of_parameter functor_ || List.exists has_functor_of_parameter inside;
  }

(* [f] with the results that it had. [f] gets the function itself, for what is in
   an application. An application can be in another one in two places, and in
   each of those the same one again, so a walk of all places would take twice as
   long for each level. *)
type mapped = t Digests.t ref

let nothing_mapped () : mapped = ref Digests.empty

let remembering ?(results = nothing_mapped ()) f =
  let rec remembered t =
    match Digests.find_opt t.digest !results with
    | Some result -> result
    | None ->
        let result = f remembered t in
        results := Digests.add t.digest result !results;
        result
  in
  remembered

let mapped_made_by ~application ~functor_ t =
  let ({ arguments; _ } as mapped) = application t in
  Made_by
    (functor_ t.functor_
    |> Option.fold ~none:mapped ~some:(fun functor_ -> make functor_ arguments)
    )

let mapped_argument ~application ~functor_ f argument =
  match argument.identity with
  | Made_by made ->
      { argument with identity = mapped_made_by ~application ~functor_ made }
  | Module ({ written_in = Application around; _ } as module_) ->
      let written_in = Application (application around) in
      { argument with identity = Module { module_ with written_in } }
  | File _ | C_headers _ | Parameter _
  | Module { written_in = File_top | Body_of _; _ } ->
      f argument

let map_arguments ?mapped ~functor_ f =
  remembering ?results:mapped
    (fun application { functor_ = applied; arguments; _ } ->
      let written_in =
        match applied.written_in with
        | (File_top | Body_of _) as written_in -> written_in
        | Application around -> Application (application around)
      in
      make
        { applied with written_in }
        (List.map (mapped_argument ~application ~functor_ f) arguments))

let map_argument ~functor_ f =
  mapped_argument ~application:(map_arguments ~functor_ f) ~functor_ f

let rec of_functor functor_ t =
  if equal_functors functor_ t.functor_ then Some t
  else
    match t.functor_.written_in with
    | File_top | Body_of _ -> None
    | Application around -> of_functor functor_ around

let written_in_inside ~application ~outer = function
  | File_top -> File_top
  | Body_of around as written_in ->
      of_functor around outer
      |> Option.fold ~none:written_in ~some:(fun t -> Application t)
  | Application around -> Application (application around)

let given_inside ~application ~outer ~functor_ ~argument given =
  match given.identity with
  | Made_by made ->
      { given with identity = mapped_made_by ~application ~functor_ made }
  | Module ({ written_in; _ } as module_) ->
      let written_in = written_in_inside ~application ~outer written_in in
      { given with identity = Module { module_ with written_in } }
  | File _ | C_headers _ | Parameter _ -> argument given

type made_inside = mapped Digests.t ref

let nothing_made_inside () = ref Digests.empty

let made_inside_of made_inside outer =
  match Digests.find_opt outer.digest !made_inside with
  | Some results -> results
  | None ->
      let results = nothing_mapped () in
      made_inside := Digests.add outer.digest results !made_inside;
      results

let inside ?(made_inside = nothing_made_inside ()) ~outer ~functor_ ~argument =
  let results = made_inside_of made_inside outer in
  remembering ~results (fun application { functor_ = applied; arguments; _ } ->
      let written_in =
        written_in_inside ~application ~outer applied.written_in
      in
      make
        { applied with written_in }
        (List.map
           (given_inside ~application ~outer ~functor_ ~argument)
           arguments))

let argument_inside ?made_inside ~outer ~functor_ ~argument =
  given_inside
    ~application:(inside ?made_inside ~outer ~functor_ ~argument)
    ~outer ~functor_ ~argument

let functor_inside ?made_inside ~outer ~functor_ ~argument named =
  let application = inside ?made_inside ~outer ~functor_ ~argument in
  let written_in = written_in_inside ~application ~outer named.written_in in
  { named with written_in }

(* Each application is looked at once, as in {!remembering}. *)
type named = { files : Named_file.t list; seen : unit Digests.t }

let named_files segments =
  let rec in_segment named = function
    | Name _ -> named
    | Applied application -> in_application named application
  and in_application ({ seen; _ } as named) { functor_; arguments; digest; _ } =
    if Digests.mem digest seen then named
    else
      let named = { named with seen = Digests.add digest () seen } in
      List.fold
        ~init:(in_written_in named functor_.written_in)
        in_argument arguments
  and in_written_in named = function
    | File_top | Body_of _ -> named
    | Application around -> in_application named around
  and in_argument named ({ identity; inside } as argument) =
    let named = { named with files = files_of argument @ named.files } in
    let named =
      match identity with
      | Made_by application -> in_application named application
      | Module { written_in; _ } -> in_written_in named written_in
      | File _ | C_headers _ | Parameter _ -> named
    in
    List.fold ~init:named in_segment inside
  in
  let { files; _ } =
    List.fold ~init:{ files = []; seen = Digests.empty } in_segment segments
  in
  files
