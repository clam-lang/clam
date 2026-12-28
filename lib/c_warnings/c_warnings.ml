module Diagnostic = Source.Diagnostic
module Span = Source.Span

type kind =
  | Format
  | Known_comparison
  | Compared_texts
  | Self_assignment
  | Endless_recursion

(* What clang is asked for: only what is about the program and not about the way
   that we write C. *)
let options =
  [
    "-Wno-everything";
    "-Wformat";
    "-Wformat-security";
    "-Wtautological-compare";
    "-Wstring-compare";
    "-Wself-assign";
    "-Winfinite-recursion";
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
  match C_headers.parse configuration ~others ~warnings:options ~path c with
  | None -> failwith "clang cannot read the generated C"
  | Some unit_ ->
      List.iter wrong_c (Clang.errors unit_);
      Clang.warnings unit_
      |> List.filter (fun ({ place; _ } : Clang.warning) ->
          Option.equal Path.equal place.file (Some path))

(* What it says about the module *)

type found = { span : Span.t; kind : kind; text : string }

(* From a line of the C to a part of the module. *)
let locate source_map ({ message; flag; place } : Clang.warning) =
  match (Source_map.find ~line:place.line source_map, kind_of_flag flag) with
  | Some span, Some kind -> { span; kind; text = message }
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

(* What was found, by the part of the source and the kind. A deferred statement
   is in the C once for each exit, and clang warns about each copy. *)
module About = Map.Make (struct
  type t = Span.t * kind

  let compare = Stdlib.compare
end)

let add_text text = function
  | None -> Some [ text ]
  | Some texts when List.exists (String.equal text) texts -> Some texts
  | Some texts -> Some (texts @ [ text ])

let diagnostics configuration ~root ~header source_map c =
  read configuration ~root ~header c
  |> List.map (locate source_map)
  |> List.fold ~init:About.empty (fun about { span; kind; text } ->
      About.update (span, kind) (add_text text) about)
  |> About.bindings
  |> List.map (fun ((span, kind), texts) -> diagnostic span kind texts)
  |> Diagnostic.sort_by_position
