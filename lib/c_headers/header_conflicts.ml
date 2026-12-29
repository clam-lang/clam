let same_place ~root (own : C_include.place) (combined : C_include.place) =
  own.offset = combined.offset
  && (Path.equal own.file combined.file
     || Path.equal (Path.join root own.file) combined.file)

(* What the macros among them expand to after the headers of every import. *)
let probe_expansions entities =
  List.mapi
    (fun i ({ name; meaning; _ } : C_include.entity) ->
      match meaning with
      | Expands_to _ -> Probe.expansion_probe (Probe.expansion_name i) name
      | One_in_program | Static_at _ -> "")
    entities
  |> String.concat ""

let is_tag cursor =
  match Clang.kind cursor with Struct | Union | Enum -> true | _ -> false

(* The definitions that a body or a type uses and that can differ for each list
   of headers. The value of an enumerator is in its enum, and a typedef is
   printed without the members of a struct with no tag that it names. *)
let internal_definitions cursor =
  Declaration.references cursor
  |> List.concat_map (fun referenced ->
      match Clang.kind referenced with
      | (Function | Variable) when Declaration.is_internal referenced ->
          [ referenced ]
      | Enumerator -> [ Clang.parent referenced ]
      | Struct | Union | Enum -> [ referenced ]
      | Typedef -> referenced :: List.filter is_tag (Clang.children referenced)
      | _ -> [])

module Texts = Set.Make (String)

let is_incomplete_type cursor =
  is_tag cursor && Option.is_none (Clang.definition cursor)

(* Whether each pair is written the same once its macros are replaced, and so is
   all that it uses. [compared] is the text of the pairs before: a function can
   call itself. A type that [a] is without can be completed by another header, but
   nothing there can depend on it. *)
let rec same_definitions ?(compared = Texts.empty) = function
  | [] -> true
  | (a, _) :: rest when is_incomplete_type a -> same_definitions ~compared rest
  | (a, b) :: rest ->
      let define cursor =
        Clang.definition cursor |> Option.value ~default:cursor
      in
      let a = define a and b = define b in
      let text = Clang.source a in
      String.equal text (Clang.source b)
      &&
      if Texts.mem text compared then same_definitions ~compared rest
      else
        let used_by_a = internal_definitions a in
        let used_by_b = internal_definitions b in
        List.compare_lengths used_by_a used_by_b = 0
        && same_definitions ~compared:(Texts.add text compared)
             (List.combine used_by_a used_by_b @ rest)

(* The functions and variables that some headers declare. *)
let values_by_name unit_ =
  Clang.declarations unit_
  |> List.filter Declaration.is_function_or_variable
  |> List.fold ~init:String.Map.empty (fun found cursor ->
      String.Map.add_to_list (Clang.name cursor) cursor found)

let find_at ~root values (name, place) =
  String.Map.find_opt name values
  |> Option.value ~default:[]
  |> List.find_opt (fun cursor ->
      Option.exists (same_place ~root place) (Declaration.place_of cursor))

(* The `static` functions and variables that it needs. *)
let statics_of ({ name; meaning; _ } : C_include.entity) =
  match meaning with
  | One_in_program -> []
  | Static_at place -> [ (name, place) ]
  | Expands_to { uses; _ } -> uses

(* What each import with a `static` that is used declares by itself. It is read
   from the root, as all of them together are, for `__FILE__` to be the same. *)
let values_alone configuration ~root ~path entities =
  List.filter (fun entity -> not (List.is_empty (statics_of entity))) entities
  |> C_include.imports
  |> List.filter_map (fun headers ->
      C_include.include_all ~root [ headers ]
      |> Header_parse.parse configuration ~path ~warnings:[ "-w" ]
      |> Option.map (fun unit_ -> (headers, values_by_name unit_)))
  |> List.to_seq |> C_include.Map.of_seq

(* What is not the same any more when the headers of all imports are in one
   file. [unit_] is that file. Say two headers have the same guard by mistake:

     // one.h                            // two.h
     #ifndef AREA                        #ifndef AREA
     #define AREA                        #define AREA
     static int area(void) {             static int area(void) {
         return 1;                           return 2;
     }                                   }
     #endif                              #endif

   A module that includes both and calls the one of `two.h` would get the one of
   `one.h`. So a `static` function has to be defined at the same place as when
   its import was read alone.

   It also has to mean the same there. After a header with `#define SIZE 7`,

     #ifndef SIZE
     #define SIZE 4
     #endif
     static int room(void) { return SIZE; }

   is `return 7;`. [same_definitions] finds that.

   A macro must have the same expansion, and each `static` function or variable
   in that has to be at the same place too. *)
let changed configuration ~root ~path unit_ (entities : C_include.entity list) =
  let valid = Probe.valid_functions ~path unit_ in
  let together = values_by_name unit_ in
  let alone = values_alone configuration ~root ~path entities in
  let is_same_static headers static =
    let find values = find_at ~root values static in
    match
      ( C_include.Map.find_opt headers alone |> Option.and_then find,
        find together )
    with
    | Some own, Some combined -> same_definitions [ (own, combined) ]
    | None, _ | _, None -> false
  in
  let is_same_expansion i ({ meaning; _ } : C_include.entity) =
    match meaning with
    | One_in_program | Static_at _ -> true
    | Expands_to { text; _ } ->
        Probe.expansion (Probe.expansion_name i) valid
        |> Option.equal String.equal (Some text)
  in
  let is_changed i (entity : C_include.entity) =
    not
      (is_same_expansion i entity
      && List.for_all (is_same_static entity.headers) (statics_of entity))
  in
  List.filteri is_changed entities
  |> List.map (fun ({ name; _ } : C_include.entity) ->
      Format.asprintf "`%s` is defined differently after the other headers" name)

(* The error with the path of its file from [root], if it is below that. *)
let from_root ~root ({ place; _ } as error : Clang.error) : Clang.error =
  let shown file =
    Path.strip_prefix ~prefix:root file |> Option.value ~default:file
  in
  { error with place = { place with file = Option.map shown place.file } }

let check configuration ~root entities =
  match C_include.imports entities with
  | [] | [ _ ] -> Ok ()
  | imports -> (
      let name = Path.of_string "clam-headers.c" in
      let path = Path.join root name in
      match
        C_include.include_all ~root imports
        ^ Probe.text_macros ^ probe_expansions entities
        |> Header_parse.parse configuration ~path ~warnings:[ "-w" ]
      with
      | None -> Error [ "clang could not read them" ]
      | Some unit_ -> (
          match Clang.errors unit_ with
          | _ :: _ as errors ->
              Error
                (List.map
                   (fun e -> from_root ~root e |> Header_parse.describe name)
                   errors)
          | [] -> (
              match changed configuration ~root ~path unit_ entities with
              | [] -> Ok ()
              | changed -> Error changed)))
