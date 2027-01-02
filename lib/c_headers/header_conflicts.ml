(* The same thing in two readings: of the headers of one import, and of those of
   every import. *)
type ('a, 'b) pair =
  | Types of 'a Clang.ty * 'b Clang.ty
  | Declarations of 'a Clang.cursor * 'b Clang.cursor

let only_if condition pairs = if condition then Some pairs else None

(* Two types where C can write `const` and it matters, as in `const char*`. *)
let qualified a b =
  only_if
    (Clang.is_const a = Clang.is_const b
    && Clang.is_volatile a = Clang.is_volatile b)
    [ Types (a, b) ]

(* C has a parameter `int numbers[4]` be an `int*`. *)
let parameters a b =
  let pointee ty =
    match Clang.shape ty with
    | Pointer pointee -> Some pointee
    | Array { element; _ } | Unsized_array element -> Some element
    | Void | Bool | Integer _ | Floating _ | Record _ | Enumeration _
    | Function_type | Invalid | Unknown_shape ->
        None
  in
  match (pointee a, pointee b) with
  | Some a, Some b -> qualified a b
  | _ -> Some [ Types (a, b) ]

let all_pairs compare a b =
  if List.compare_lengths a b <> 0 then None
  else
    List.map2 compare a b
    |> List.fold ~init:(Some []) (fun all pairs ->
        match (all, pairs) with
        | Some all, Some pairs -> Some (List.rev_append pairs all)
        | None, _ | _, None -> None)

let signatures (a : _ Clang.signature) (b : _ Clang.signature) =
  if a.is_variadic <> b.is_variadic then None
  else
    all_pairs parameters a.params b.params
    |> Option.map (fun params -> Types (a.result, b.result) :: params)

let members a b =
  let is_same_place =
    match (Clang.kind a, Clang.kind b) with
    | Field, Field ->
        String.equal (Clang.name a) (Clang.name b)
        && Clang.field_bit_offset a = Clang.field_bit_offset b
        && Clang.bit_width a = Clang.bit_width b
    | _ -> Clang.is_anonymous_member a && Clang.is_anonymous_member b
  in
  if is_same_place then qualified (Clang.type_ a) (Clang.type_ b) else None

(* A struct that [a] is without can be completed by another header, but nothing
   there can depend on it. *)
let records a b =
  match (Clang.definition a, Clang.definition b) with
  | None, _ -> Some []
  | Some _, None -> None
  | Some a, Some b ->
      let is_same_layout =
        Clang.kind a = Clang.kind b
        && Clang.size (Clang.type_ a) = Clang.size (Clang.type_ b)
        && Clang.alignment (Clang.type_ a) = Clang.alignment (Clang.type_ b)
      in
      if is_same_layout then
        all_pairs members (Declaration.members_of a) (Declaration.members_of b)
      else None

let enumerators a b =
  let value cursor =
    Clang.enumerator_value ~enum:(Clang.parent cursor) cursor
  in
  only_if
    (String.equal (Clang.name a) (Clang.name b) && Z.equal (value a) (value b))
    []

(* C can compare a parameter with an enumerator, so those count too. *)
let enums a b =
  match (Clang.definition a, Clang.definition b) with
  | None, _ -> Some []
  | Some _, None -> None
  | Some a, Some b ->
      all_pairs enumerators
        (Declaration.enumerators_of a)
        (Declaration.enumerators_of b)
      |> Option.map (fun parts ->
          Types (Clang.enum_type a, Clang.enum_type b) :: parts)

(* The parts of two types that have to be the same for the types to be, or [None]
   if they already differ. *)
let type_parts a b =
  match (Clang.shape a, Clang.shape b) with
  | Void, Void | Bool, Bool -> Some []
  | Integer a, Integer b -> only_if (Integer.equal a b) []
  | Floating a, Floating b -> only_if (Floating.equal a b) []
  | Pointer a, Pointer b -> qualified a b
  | Array a, Array b when a.length <> b.length -> None
  | ( (Array { element = a; _ } | Unsized_array a),
      (Array { element = b; _ } | Unsized_array b) ) ->
      qualified a b
  | Function_type, Function_type ->
      signatures (Clang.signature a) (Clang.signature b)
  | Record a, Record b -> records a b
  | Enumeration a, Enumeration b -> enums a b
  | Invalid, Invalid | Unknown_shape, Unknown_shape ->
      only_if (String.equal (Clang.text a) (Clang.text b)) []
  | ( ( Void | Bool | Integer _ | Floating _ | Pointer _ | Record _
      | Enumeration _ | Function_type | Array _ | Unsized_array _ | Invalid
      | Unknown_shape ),
      _ ) ->
      None

(* Two functions or variables with their bodies: they are written the same once
   the macros are replaced, and use the same. *)
let written a b =
  if String.equal (Clang.source a) (Clang.source b) then
    all_pairs
      (fun a b -> Some [ Declarations (a, b) ])
      (Declaration.references a) (Declaration.references b)
  else None

(* A `static` is compared with its body. Of anything else that has a linkage,
   the program has one, so only its type can differ. *)
let declaration_parts a b =
  let define cursor = Clang.definition cursor |> Option.value ~default:cursor in
  match (Clang.kind a, Clang.kind b) with
  | (Function | Variable), (Function | Variable) -> (
      match (Declaration.is_internal a, Declaration.is_internal b) with
      | true, true -> written (define a) (define b)
      | false, false -> Some [ Types (Clang.type_ a, Clang.type_ b) ]
      | true, false | false, true -> None)
  | (Struct | Union | Enum | Typedef), (Struct | Union | Enum | Typedef) ->
      qualified (Clang.type_ a) (Clang.type_ b)
  | Enumerator, Enumerator -> enumerators a b
  | a, b -> only_if (a = b) []

(* What was compared before. A struct can have a pointer to itself, a function can call
   itself, and many functions can take one enum.

   The pairs are found by the name and the place of the first of the two. That
   does not tell all of them apart: a macro can declare several structs in one
   place, and one struct can be compared with two others. *)
module Compared = struct
  module Keys = Map.Make (struct
    type t = string * Clang.place

    let compare = Stdlib.compare
  end)

  type ('a, 'b) t = ('a Clang.cursor * 'b Clang.cursor) list Keys.t

  let empty : _ t = Keys.empty
  let key_of cursor = (Clang.name cursor, Clang.place cursor)

  let mem (a, b) t =
    Keys.find_opt (key_of a) t
    |> Option.value ~default:[]
    |> List.exists (fun (a', b') -> Clang.equal a a' && Clang.equal b b')

  let add (a, b) t = Keys.add_to_list (key_of a) (a, b) t
end

let compared_once = function
  | Declarations (a, b) when Declaration.is_function_or_variable a -> Some (a, b)
  | Declarations _ -> None
  | Types (a, b) -> (
      match (Clang.shape a, Clang.shape b) with
      | Record a, Record b | Enumeration a, Enumeration b -> Some (a, b)
      | _ -> None)

let parts_of = function
  | Types (a, b) -> type_parts a b
  | Declarations (a, b) -> declaration_parts a b

(* Compares the two of each pair, with all that they use. The result is
   [compared] with all of these, or [None] if two of them differ. *)
let rec compare_all compared = function
  | [] -> Some compared
  | pair :: rest -> (
      match compared_once pair with
      | Some cursors when Compared.mem cursors compared ->
          compare_all compared rest
      | recursive -> (
          let compared =
            Option.fold ~none:compared
              ~some:(fun cursors -> Compared.add cursors compared)
              recursive
          in
          match parts_of pair with
          | None -> None
          | Some parts -> compare_all compared (List.rev_append parts rest)))

type 'unit reading = {
  errors : Clang.error list;  (** those in the headers *)
  probes : 'unit Clang.cursor String.Map.t;  (** the valid ones, by name *)
}

let file_name = Path.of_string "clam-headers.c"

(* The headers of [imports], and after them a value probe of each entity, by its
   number. [use] is given what clang says about them. The probes are in a file of
   their own, so that an error in one is not taken for one of the headers. *)
let with_reading configuration ~root imports entities
    (use : 'unit. 'unit reading -> 'a) =
  let probes = Path.join root (Path.of_string "clam-probes.c") in
  let text =
    entities
    |> List.map (fun (i, ({ use; _ } : C_include.entity)) ->
        match use with
        | Value name -> Probe.value_probe i name
        | Type text -> Probe.type_probe i text)
    |> String.concat ""
  in
  Header_parse.with_unit configuration
    ~others:[ (probes, text) ]
    ~path:(Path.join root file_name) ~macros:Left_out ~warnings:[ "-w" ]
    (C_include.include_all ~root imports ^ "#include \"clam-probes.c\"\n")
    (fun unit_ ->
      use
        {
          errors =
            Clang.errors unit_
            |> List.filter (fun ({ place; _ } : Clang.error) ->
                place.file <> Some probes);
          probes = Probe.valid_functions ~path:probes unit_;
        })

(* Those of the numbered [entities] whose probes are not the same in [alone] and in
   [together]. *)
let changed_between alone together entities =
  let compare_probes compared i =
    let find probes = String.Map.find_opt (Probe.value_name i) probes in
    match (find alone, find together) with
    | Some alone, Some together ->
        written alone together |> Option.and_then (compare_all compared)
    | None, _ | _, None -> None
  in
  (* What is the same for one entity is not compared again for the next. *)
  let add (compared, changed) ((i, _) as entity) =
    match compare_probes compared i with
    | Some compared -> (compared, changed)
    | None -> (compared, entity :: changed)
  in
  let _, changed = List.fold ~init:(Compared.empty, []) add entities in
  changed

(* The entities that mean something else in [together], the reading of every
   import, than after the headers of their own import.

   Our C names each of them, and the value probe of one is that name:

     void clam_value_0(void) { __auto_type clam_value = (room); }

   So whatever clang finds for the name there is what our C gets. The two probes
   have to be the same, with all that they use. Take a `room.h` that is read
   after a header with `#define SIZE 7`:

     #ifndef SIZE
     #define SIZE 4
     #endif
     static int room(void) { return SIZE; }     the text of its body differs
     struct box { int cells[SIZE]; };
     int fill(struct box* box);                 its type has a struct that does
     #define ROOM (room() + 1)                  the text is the same, but not
                                                the `room` that it uses *)
let changed configuration ~root together entities =
  let numbered = List.mapi (fun i entity -> (i, entity)) entities in
  let of_import headers =
    List.filter
      (fun (_, (entity : C_include.entity)) ->
        C_include.equal entity.headers headers)
      numbered
  in
  let changed_in headers =
    let entities = of_import headers in
    with_reading configuration ~root [ headers ] entities
      (fun { probes = alone; _ } -> changed_between alone together entities)
    |> Option.value ~default:entities
  in
  C_include.imports entities |> List.concat_map changed_in
  |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
  |> List.map
       (fun (_, ({ use = Value name | Type name; _ } : C_include.entity)) ->
         Format.asprintf
           "`%s`, or something that it uses, is defined differently after the \
            other headers"
           name)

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
      let differences { errors; probes } =
        match errors with
        | _ :: _ ->
            List.map
              (fun e -> from_root ~root e |> Header_parse.describe file_name)
              errors
        | [] -> changed configuration ~root probes entities
      in
      let numbered = List.mapi (fun i entity -> (i, entity)) entities in
      match with_reading configuration ~root imports numbered differences with
      | None -> Error [ "clang could not read them" ]
      | Some [] -> Ok ()
      | Some differences -> Error differences)
