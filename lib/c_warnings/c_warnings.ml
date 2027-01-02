module Diagnostic = Source.Diagnostic
module Span = Source.Span

type kind =
  | Format
  | Known_comparison
  | Compared_texts
  | Self_assignment
  | Endless_recursion
  | Null_argument
  | Deprecated
  | Marked_call
  | Without_text of { flag : string }

type without_text = Is_shown | Raises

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
    "-Wdeprecated-declarations";
    "-Wincompatible-function-pointer-types";
  ]

(* What clang says of a pointer to a function that is used as one of another type.
   Its message has both types in full. To clang, a `noescape` on a parameter is such
   a difference, and not to Clam. Any other is a mistake in the C that we write. *)
let is_about_function_type ({ flag; _ } : Clang.warning) =
  String.equal flag "-Wincompatible-function-pointer-types"

let is_about_noescape ({ message; _ } as warning : Clang.warning) =
  is_about_function_type warning
  && Option.is_some (String.find ~from:0 "__attribute__((noescape))" message)

(* A flag can be a part of the one that turns it on: `-Wformat` turns on
   `-Wformat-extra-args`. *)
let kind_of_flag flag =
  let is prefix = String.starts_with ~prefix flag in
  if is "-Wformat" then Format
  else if is "-Wtautological" then Known_comparison
  else if is "-Wstring-compare" then Compared_texts
  else if is "-Wself-assign" then Self_assignment
  else if is "-Winfinite-recursion" then Endless_recursion
  else if is "-Wnonnull" then Null_argument
  else if is "-Wdeprecated-declarations" then Deprecated
  else Without_text { flag }

(* What clang says *)

(* An error in C that we made is a mistake in the compiler. *)
let wrong_c ({ place; message; _ } : Clang.error) =
  failwith
    (Format.asprintf "clang cannot read line %d of the generated C: %s"
       place.line message)

type read = Warnings of Clang.warning list | Nested_too_deeply of Clang.error

(* Clang stops at this one. The program is valid, and only too deep for it. *)
let is_about_nesting ({ message; _ } : Clang.error) =
  String.starts_with message ~prefix:"bracket nesting level exceeded maximum"

(* What clang says about the C, without the warnings about the headers that it
   includes.

   Clang is given the C and `clam.h` as files that do not exist, in a directory
   that does not exist either. So no file of the program can be taken for
   `clam.h`. *)
let read configuration ~root ~header c =
  let directory = Path.(root / "clam-generated") in
  let path = Path.(directory / "module.c") in
  let others = [ (Path.(directory / "clam.h"), header) ] in
  let read unit_ =
    match Clang.errors unit_ with
    | [ error ] when is_about_nesting error -> Nested_too_deeply error
    | errors ->
        List.iter wrong_c errors;
        Warnings
          (Clang.warnings unit_
          |> List.filter (fun ({ place; _ } : Clang.warning) ->
              Option.equal Path.equal place.file (Some path)))
  in
  match
    C_headers.with_unit configuration ~others ~macros:Left_out ~warnings:options
      ~path c read
  with
  | None -> failwith "clang cannot read the generated C"
  | Some read -> read

(* What it says about the source *)

type found = { place : Source_map.place; kind : kind; text : string }

(* Whether clang says of a struct or a typedef that it is deprecated. The C that
   we write names a type in many places where the program does not. What clang
   says is made of the name alone: `'pair' is deprecated: use point`. *)
let is_about_type ({ headers; _ } : Core.t) { Clang.message; flag; _ } =
  let is_named name =
    String.starts_with ~prefix:(Format.asprintf "'%s' is " name) message
  in
  let is_named_by : C_include.entity -> bool = function
    | { use = Type written; _ } ->
        String.split_on_char ' ' written |> List.exists is_named
    | { use = Value _; _ } -> false
  in
  kind_of_flag flag = Deprecated && List.exists is_named_by headers

(* From a line of the C to a part of the source. The C has lines of its own that
   name a deprecated member, to check where it is in its struct. *)
let locate source_map ~without_text
    ({ message; flag; place } as warning : Clang.warning) =
  let fail () =
    failwith
      (Format.asprintf "clang warns about line %d of the generated C: %s [%s]"
         place.line message flag)
  in
  if is_about_function_type warning then fail ()
  else
    match
      ( Source_map.find ~line:place.line source_map,
        kind_of_flag flag,
        without_text )
    with
    | None, Deprecated, _ -> None
    | None, _, _ | Some _, Without_text _, Raises -> fail ()
    | Some place, kind, _ -> Some { place; kind; text = message }

(* The warning for all that clang says about one part of the source. [texts] is
   that in its own words. They are only shown where they say more than we do: the
   types of a format, or what the header says of a deprecated name, or where we have
   no text. *)
let diagnostic span kind texts =
  let clang_says () =
    List.map (fun text -> Diagnostic.Note ("clang says: " ^ text)) texts
  in
  match kind with
  | Format ->
      Diagnostic.warning span "suspicious format string" ~notes:(clang_says ())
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
        "null pointer for an argument that must not be null"
        ~label:"an argument here is null"
        ~notes:[ Note "the C header marks the function as `nonnull`" ]
  | Deprecated ->
      Diagnostic.warning span "use of a deprecated name of a C header"
        ~notes:(clang_says ())
  | Marked_call ->
      Diagnostic.warning span "call of a function that its C header warns of"
        ~notes:
          (List.map
             (fun text -> Diagnostic.Note ("the header says: " ^ text))
             texts)
  | Without_text { flag } ->
      Diagnostic.warning span "clang warns about the C that this is compiled to"
        ~notes:
          (clang_says ()
          @ [
              Note
                (Format.asprintf
                   "clam has no text of its own for `%s` yet: please report \
                    this"
                   flag);
            ])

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

let nested_too_deeply source_map ({ place; message } as error : Clang.error) =
  match Source_map.find ~line:place.line source_map with
  | None -> wrong_c error
  | Some { file; span } ->
      Path.Map.singleton file
        [
          Diagnostic.error span "code is nested too deeply"
            ~notes:
              [
                Note ("clang says: " ^ message);
                Help "move a part of it into a function of its own";
              ];
        ]

let about_program source_map ~without_text ~core warnings =
  let add_to_file file diagnostic by_file =
    let add found = Some (diagnostic :: Option.value ~default:[] found) in
    Path.Map.update file add by_file
  in
  let marked_calls =
    Marked_calls.find core
    |> List.map (fun (place, text) -> { place; kind = Marked_call; text })
  in
  warnings
  |> List.filter (fun warning -> not (is_about_type core warning))
  |> List.filter_map (locate source_map ~without_text)
  |> List.append marked_calls
  |> List.fold ~init:About.empty (fun about { place; kind; text } ->
      About.update (place, kind) (add_text text) about)
  |> About.bindings
  |> List.fold ~init:Path.Map.empty
       (fun by_file (({ Source_map.file; span }, kind), texts) ->
         add_to_file file (diagnostic span kind texts) by_file)
  |> Path.Map.map Diagnostic.sort_by_position

type result = {
  diagnostics : Diagnostic.t list Path.Map.t;
  lines_with_noescape : int list;
}

let in_c configuration ~root ~header ~without_text source_map ~core c =
  match read configuration ~root ~header c with
  | Nested_too_deeply error ->
      {
        diagnostics = nested_too_deeply source_map error;
        lines_with_noescape = [];
      }
  | Warnings warnings ->
      let noescape, others = List.partition is_about_noescape warnings in
      {
        diagnostics = about_program source_map ~without_text ~core others;
        lines_with_noescape =
          List.map (fun ({ place; _ } : Clang.warning) -> place.line) noescape;
      }
