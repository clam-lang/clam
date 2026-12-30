(* Functors in files that include each other, where some lead back to themselves:

     m0.clmi    module f(elem : common::Any) : common::Any;
     m0.clm     module m1 = #include "m1";
                module f(elem : common::Any) { module k0 = m1::f(elem); ... }
     m1.clm     module m0 = #include "m0";
                module f(elem : common::Any) { module k0 = m0::f(elem); ... }

   A file can also have a functor `h`, whose parameter `c` has a functor `f`, and
   a functor `k`, whose parameter `d` has a functor `h`. So `m2::h(m1, elem)` can
   apply `m1::f`, though only the one who writes it names that:

     m2.clm     module h(c : common::HasF, elem : common::Any) {
                    module k0 = c::f(elem);
                    ...
                }
                module k(d : common::HasH, c : common::HasF, elem : common::Any) {
                    module k0 = d::h(c, elem);
                    ...
                }

   A file is rejected if one of its functors leads to one that leads back to
   itself, and any other file is accepted. The program is a graph with an arrow
   from each functor to those that it names in its applications, so it is known
   which is right. OCaml has no files that include each other. *)

open Choice

type name = F | H | K
type place = { file : int; name : name }

(* A module that an application uses: a parameter of the functor around it, or a
   file. *)
type source = Parameter | File of int

type application =
  | Applies_f of source  (** `c::f(elem)` or `m1::f(elem)` *)
  | Applies_h of { of_ : source; c : source }
      (** `d::h(c, elem)` or `m2::h(m1, elem)` *)
  | Applies_k of { file : int; d : source; c : source }
      (** `m3::k(m2, m1, elem)` *)

type functor_ = { place : place; applies : application list }

let module_ file = Format.asprintf "m%d" file
let text_of_name = function F -> "f" | H -> "h" | K -> "k"

type files = { all : int list; with_h : int list; with_k : int list }

let application random ~backwards { all; with_h; with_k } { file; name } =
  let allowed files =
    List.filter
      (fun other ->
        other < file || (other > file && happens random ~percent:backwards))
      files
  in
  let sources files = List.map (fun file -> File file) (allowed files) in
  let has_f =
    match name with
    | F -> sources all
    | H | K -> Parameter :: Parameter :: sources all
  in
  let has_h =
    match name with
    | F | H -> sources with_h
    | K -> Parameter :: Parameter :: sources with_h
  in
  (* A functor sees those of its file that are above it. *)
  let own_f, own_h =
    match name with
    | F -> ([], [])
    | H -> ([ File file ], [])
    | K ->
        ( [ File file ],
          if List.exists (Int.equal file) with_h then [ File file ] else [] )
  in
  let by_f = List.map (fun of_ -> Applies_f of_) (own_f @ has_f) in
  let by_h, by_k =
    match has_f with
    | [] -> ([], [])
    | _ :: _ -> (
        let c () = one_of random has_f in
        ( List.map (fun of_ -> Applies_h { of_; c = c () }) (own_h @ has_h),
          match has_h with
          | [] -> []
          | _ :: _ ->
              List.map
                (fun file ->
                  Applies_k { file; d = one_of random has_h; c = c () })
                (allowed with_k) ))
  in
  match
    List.filter (fun choices -> choices <> []) [ by_f; by_h; by_h; by_k ]
  with
  | [] -> None
  | kinds -> Some (one_of random (one_of random kinds))

let functors random =
  let all = List.init (2 + below random 3) Fun.id in
  let some percent = List.filter (fun _ -> happens random ~percent) all in
  let files = { all; with_h = some 60; with_k = some 40 } in
  let backwards = one_of random [ 0; 20; 60 ] in
  let functor_ name file =
    let place = { file; name } in
    let applies =
      List.init (below random 3) (fun _ ->
          application random ~backwards files place)
      |> List.filter_map Fun.id
    in
    { place; applies }
  in
  ( all,
    List.map (functor_ F) all
    @ List.map (functor_ H) files.with_h
    @ List.map (functor_ K) files.with_k )

let leads_to application =
  let named name = function
    | Parameter -> []
    | File file -> [ { file; name } ]
  in
  match application with
  | Applies_f of_ -> named F of_
  | Applies_h { of_; c } -> named H of_ @ named F c
  | Applies_k { file; d; c } -> ({ file; name = K } :: named H d) @ named F c

(* Those of [functors] that lead to one that leads back to itself: those that
   lead only to what comes to an end are taken away until no more can be. *)
let rec without_an_end functors =
  let is_left place = List.exists (fun other -> other.place = place) functors in
  let left =
    List.filter
      (fun { applies; _ } ->
        List.exists is_left (List.concat_map leads_to applies))
      functors
  in
  if List.compare_lengths left functors = 0 then left else without_an_end left

let header { place = { name; _ }; _ } =
  let parameters =
    match name with
    | F -> ""
    | H -> "c : common::HasF, "
    | K -> "d : common::HasH, c : common::HasF, "
  in
  Format.asprintf "module %s(%selem : common::Any) : common::Any"
    (text_of_name name) parameters

let functor_text ({ place; applies } as functor_) =
  let given ~parameter = function
    | Parameter -> parameter
    | File file -> module_ file
  in
  let functor_of ~parameter name = function
    | File file when file = place.file -> text_of_name name
    | source ->
        Format.asprintf "%s::%s" (given ~parameter source) (text_of_name name)
  in
  let c = given ~parameter:"c" in
  let applied = function
    | Applies_f of_ ->
        Format.asprintf "%s(elem)" (functor_of ~parameter:"c" F of_)
    | Applies_h { of_; c = c_ } ->
        Format.asprintf "%s(%s, elem)" (functor_of ~parameter:"d" H of_) (c c_)
    | Applies_k { file; d; c = c_ } ->
        Format.asprintf "%s::k(%s, %s, elem)" (module_ file)
          (given ~parameter:"d" d) (c c_)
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

module type HasH {
    module h(c : HasF, elem : Any) : Any;
}
|}

let is_circle_error message =
  String.starts_with ~prefix:"functor `" message
  && String.ends_with ~suffix:"` is applied in its own body" message

let%expect_test "a functor that leads back to itself is found" =
  let judge counts seed =
    let ((all, functors) as program) =
      functors (Random.State.make [| seed |])
    in
    let texts = files program in
    let endless = without_an_end functors in
    let judge_file (right, circles) file =
      let has_circle =
        List.exists (fun { place; _ } -> place.file = file) endless
      in
      let differs said =
        Format.printf "@.Program %d, %s@." seed (module_ file);
        List.iter
          (fun (name, text) -> Format.printf "--- %s@.%s" name text)
          texts;
        Format.printf "--- clamc@.%s@." said;
        (right, circles)
      in
      match (Checked.check [ module_ file ^ ".clm" ], has_circle) with
      | Accepted, false -> (right + 1, circles)
      | Rejected { messages; _ }, true
        when List.for_all is_circle_error messages ->
          (right, circles + 1)
      | Accepted, true -> differs "accepts it"
      | Rejected { report; _ }, _ -> differs report
      | Raised exception_, _ -> differs exception_
    in
    Checked.in_new_directory (fun () ->
        List.iter
          (fun (name, text) -> Checked.write name text)
          (("common.clm", common) :: texts);
        List.fold ~init:counts judge_file all)
  in
  let right, circles = List.fold ~init:(0, 0) judge (List.init 200 Fun.id) in
  Format.printf "%d files without a circle, %d with one@." right circles;
  [%expect {| 441 files without a circle, 154 with one |}]
