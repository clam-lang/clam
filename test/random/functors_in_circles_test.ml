(* Functors in files that include each other, where some lead back to themselves:

     m0.clmi    module f(elem : common::Any) : common::Any;
     m0.clm     module m1 = #include "m1";
                module f(elem : common::Any) { module k0 = m1::f(elem); ... }
     m1.clm     module m0 = #include "m0";
                module f(elem : common::Any) { module k0 = m0::f(elem); ... }

   A file can also have a functor `h`, whose parameter `c` has a functor `f`. So
   `m2::h(m1, elem)` can apply `m1::f`, though only the one who writes it names
   that:

     m2.clm     module h(c : common::HasF, elem : common::Any) {
                    module k0 = c::f(elem);
                    ...
                }

   Such a program has to be rejected, and any other accepted. The program is a
   graph with an arrow from each functor to those that it names in its
   applications, so it is known which is right. OCaml has no files that include
   each other. *)

open Choice

type name = F | H
type place = { file : int; name : name }

(* A module that has an `f`. *)
type has_f = Parameter | File of int

type application =
  | Applies_f of has_f  (** `c::f(elem)` or `m1::f(elem)` *)
  | Applies_h of { file : int; given : has_f }  (** `m2::h(m1, elem)` *)

type functor_ = { place : place; applies : application list }

let module_ file = Format.asprintf "m%d" file
let text_of_name = function F -> "f" | H -> "h"

let application random ~backwards ~files_with_h files { file; name } =
  let allowed other =
    other < file || (other > file && happens random ~percent:backwards)
  in
  let from_files = List.filter allowed files |> List.map (fun i -> File i) in
  let has_f =
    match name with
    | F -> from_files
    | H -> Parameter :: Parameter :: from_files
  in
  (* `h` comes after the `f` of its file. *)
  let own = match name with F -> [] | H -> [ Applies_f (File file) ] in
  let by_h =
    match has_f with
    | [] -> []
    | _ :: _ ->
        List.filter allowed files_with_h
        |> List.map (fun file ->
            Applies_h { file; given = one_of random has_f })
  in
  match own @ by_h @ by_h @ List.map (fun f -> Applies_f f) has_f with
  | [] -> None
  | choices -> Some (one_of random choices)

let functors random =
  let files = List.init (2 + below random 3) Fun.id in
  let files_with_h = List.filter (fun _ -> happens random ~percent:60) files in
  let backwards = one_of random [ 0; 20; 60 ] in
  let functor_ place =
    let applies =
      List.init (below random 3) (fun _ ->
          application random ~backwards ~files_with_h files place)
      |> List.filter_map Fun.id
    in
    { place; applies }
  in
  ( files,
    List.map (fun file -> functor_ { file; name = F }) files
    @ List.map (fun file -> functor_ { file; name = H }) files_with_h )

let leads_to application =
  let f = function Parameter -> [] | File file -> [ { file; name = F } ] in
  match application with
  | Applies_f has_f -> f has_f
  | Applies_h { file; given } -> { file; name = H } :: f given

(* Whether one of [functors] leads back to itself: those that lead only to what
   comes to an end are taken away until none is left, or no more can be. *)
let rec has_circle functors =
  let is_left place = List.exists (fun other -> other.place = place) functors in
  let left =
    List.filter
      (fun { applies; _ } ->
        List.exists is_left (List.concat_map leads_to applies))
      functors
  in
  match left with
  | [] -> false
  | _ :: _ -> List.compare_lengths left functors = 0 || has_circle left

let header { place = { name; _ }; _ } =
  let parameter = match name with F -> "" | H -> "c : common::HasF, " in
  Format.asprintf "module %s(%selem : common::Any) : common::Any"
    (text_of_name name) parameter

let functor_text ({ place; applies } as functor_) =
  let has_f = function Parameter -> "c" | File file -> module_ file in
  let applied = function
    | Applies_f (File file) when file = place.file -> "f(elem)"
    | Applies_f of_ -> Format.asprintf "%s::f(elem)" (has_f of_)
    | Applies_h { file; given } ->
        Format.asprintf "%s::h(%s, elem)" (module_ file) (has_f given)
  in
  let application i application =
    Format.asprintf "    module k%d = %s;" i (applied application)
  in
  String.concat "\n"
    ([ header functor_ ^ " {" ]
    @ List.mapi application applies
    @ [ "    type Key = elem::Key;"; ""; "    int go() { return 1; }"; "}"; "" ]
    )

let files (files, functors) =
  let in_file file =
    let own = List.filter (fun { place; _ } -> place.file = file) functors in
    let includes =
      List.filter (fun other -> other <> file) files
      |> List.map (fun other ->
          Format.asprintf {|module %s = #include "%s";|} (module_ other)
            (module_ other))
    in
    let interface =
      {|module common = #include "common";|}
      :: List.map (fun functor_ -> header functor_ ^ ";") own
    in
    [
      (module_ file ^ ".clmi", String.concat "\n" interface ^ "\n");
      ( module_ file ^ ".clm",
        String.concat "\n" (includes @ List.map functor_text own) );
    ]
  in
  List.concat_map in_file files

let common =
  {|module type Any {
    type Key;
    int go();
}

module type HasF { module f(elem : Any) : Any; }
|}

let is_circle_error message =
  String.starts_with ~prefix:"functor `" message
  && String.ends_with ~suffix:"` is applied in its own body" message

let%expect_test "a functor that leads back to itself is found" =
  let judge (right, circles) seed =
    let ((_, functors) as program) = functors (Random.State.make [| seed |]) in
    let texts = files program in
    let verdict =
      Checked.in_new_directory (fun () ->
          List.iter
            (fun (name, text) -> Checked.write name text)
            (("common.clm", common) :: texts);
          List.map (fun (name, _) -> name) texts
          |> List.filter (String.ends_with ~suffix:".clm")
          |> Checked.check)
    in
    let differs said =
      Format.printf "@.Program %d@." seed;
      List.iter (fun (name, text) -> Format.printf "--- %s@.%s" name text) texts;
      Format.printf "--- clamc@.%s@." said;
      (right, circles)
    in
    match (verdict, has_circle functors) with
    | Accepted, false -> (right + 1, circles)
    | Rejected { messages; _ }, true when List.for_all is_circle_error messages
      ->
        (right, circles + 1)
    | Accepted, true -> differs "accepts it"
    | Rejected { report; _ }, _ -> differs report
    | Raised exception_, _ -> differs exception_
  in
  let right, circles = List.fold ~init:(0, 0) judge (List.init 200 Fun.id) in
  Format.printf "%d without a circle, %d with one@." right circles;
  [%expect {| 149 without a circle, 51 with one |}]
