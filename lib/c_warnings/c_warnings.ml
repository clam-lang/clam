module Diagnostic = Source.Diagnostic
module Span = Source.Span

type kind =
  | Format
  | Known_comparison
  | Compared_texts
  | Self_assignment
  | Endless_recursion
  | Null_argument

(* What clang is asked for: only what is about the program and not about the way
   that we write C. The C has to be that of the standard, or [wrong_c] raises. *)
let options =
  [
    "-Wno-everything";
    "-Werror=pedantic";
    "-Wformat";
    "-Wformat-security";
    "-Wtautological-compare";
    "-Wstring-compare";
    "-Wself-assign";
    "-Winfinite-recursion";
    "-Wnonnull";
  ]

(* A flag can be a part of the one that turns it on: `-Wformat` turns on
   `-Wformat-extra-args`. *)
let kind_of_flag flag =
  let is prefix = String.starts_with ~prefix flag in
  if is "-Wformat" then Some Format
  else if is "-Wtautological" then Some Known_comparison
  else if is "-Wstring-compare" then Some Compared_texts
  else if is "-Wself-assign" then Some Self_assignment
  else if is "-Winfinite-recursion" then Some Endless_recursion
  else if is "-Wnonnull" then Some Null_argument
  else None

(* What clang says *)

(* An error in C that we made is a mistake in the compiler. *)
let wrong_c ({ place; message; _ } : Clang.error) =
  failwith
    (Format.asprintf "clang cannot read line %d of the generated C: %s"
       place.line message)

(* The warnings about the C, without those about the headers that it includes.

   Clang is given the C and `clam.h` as files that do not exist, in a directory
   that does not exist either. So no file of the program can be taken for
   `clam.h`. *)
let read configuration ~root ~header c =
  let directory = Path.(root / "clam-generated") in
  let path = Path.(directory / "module.c") in
  let others = [ (Path.(directory / "clam.h"), header) ] in
  let warnings unit_ =
    List.iter wrong_c (Clang.errors unit_);
    Clang.warnings unit_
    |> List.filter (fun ({ place; _ } : Clang.warning) ->
        Option.equal Path.equal place.file (Some path))
  in
  match
    C_headers.with_unit configuration ~others ~warnings:options ~path c warnings
  with
  | None -> failwith "clang cannot read the generated C"
  | Some warnings -> warnings

(* What it says about the source *)

type found = { place : Source_map.place; kind : kind; text : string }

(* From a line of the C to a part of the source. *)
let locate source_map ({ message; flag; place } : Clang.warning) =
  match (Source_map.find ~line:place.line source_map, kind_of_flag flag) with
  | Some place, Some kind -> { place; kind; text = message }
  | None, _ | _, None ->
      failwith
        (Format.asprintf "clang warns about line %d of the generated C: %s [%s]"
           place.line message flag)

(* The warning for all that clang says about one part of the source. [texts] is
   that in its own words. They are only shown for a format, where they say more
   than we do: the types, or which part of the format is wrong. *)
let diagnostic span kind texts =
  match kind with
  | Format ->
      let notes =
        List.map (fun text -> Diagnostic.Note ("clang says: " ^ text)) texts
      in
      Diagnostic.warning span "suspicious format string" ~notes
  | Known_comparison ->
      Diagnostic.warning span "comparison always has the same result"
  | Compared_texts ->
      Diagnostic.warning span "comparison with a string literal"
        ~label:"compares addresses, not text"
  | Self_assignment ->
      Diagnostic.warning span "assignment of a variable to itself"
        ~label:"has no effect"
  | Endless_recursion ->
      Diagnostic.warning span "function always calls itself"
        ~label:"never returns"
  | Null_argument ->
      Diagnostic.warning span
        "null pointer for a parameter that must not be null"
        ~label:"an argument here is null"
        ~notes:[ Note "the C header marks the parameter as `nonnull`" ]

(* What was found, by the part of the source and the kind. A deferred statement
   is in the C once for each exit, and clang warns about each copy. *)
module About = Map.Make (struct
  type t = Source_map.place * kind

  let compare = Stdlib.compare
end)

let add_text text = function
  | None -> Some [ text ]
  | Some texts when List.exists (String.equal text) texts -> Some texts
  | Some texts -> Some (texts @ [ text ])

let diagnostics configuration ~root ~header source_map c =
  let add_to_file file diagnostic by_file =
    let add found = Some (diagnostic :: Option.value ~default:[] found) in
    Path.Map.update file add by_file
  in
  read configuration ~root ~header c
  |> List.map (locate source_map)
  |> List.fold ~init:About.empty (fun about { place; kind; text } ->
      About.update (place, kind) (add_text text) about)
  |> About.bindings
  |> List.fold ~init:Path.Map.empty
       (fun by_file (({ Source_map.file; span }, kind), texts) ->
         add_to_file file (diagnostic span kind texts) by_file)
  |> Path.Map.map Diagnostic.sort_by_position
