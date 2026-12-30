(* Functors in files that include each other, where some lead back to themselves:

     m0.clmi    module f0(elem : common::Any) : common::Any;
     m0.clm     module m1 = #include "m1";
                module f0(elem : common::Any) { module k0 = m1::f0(elem); ... }
     m1.clm     module m0 = #include "m0";
                module f0(elem : common::Any) { module k0 = m0::f0(elem); ... }

   Such a program has to be rejected, and any other accepted. The program is a
   graph with an arrow from each functor to those that it applies, so it is known
   which is right. OCaml has no files that include each other. *)

open Choice

type functor_ = { file : int; index : int; applies : (int * int) list }

let module_ file = Format.asprintf "m%d" file

let functors random =
  let files = 2 + below random 3 in
  let places =
    List.init files (fun file ->
        List.init (1 + below random 2) (fun index -> (file, index)))
    |> List.concat
  in
  (* A functor can name only those above it in its own file. *)
  let can_apply (file, index) (other, at) = other <> file || at < index in
  let backwards = one_of random [ 0; 20; 60 ] in
  let applies ((file, _) as place) =
    let choices =
      List.filter
        (fun ((other, _) as to_) ->
          can_apply place to_
          && (other <= file || happens random ~percent:backwards))
        places
    in
    match choices with
    | [] -> []
    | _ :: _ -> List.init (below random 3) (fun _ -> one_of random choices)
  in
  ( files,
    List.map
      (fun ((file, index) as place) -> { file; index; applies = applies place })
      places )

(* Whether one of [functors] leads back to itself: those that apply only what
   comes to an end are taken away until none is left, or no more can be. *)
let rec has_circle functors =
  let is_left (file, index) =
    List.exists
      (fun functor_ -> functor_.file = file && functor_.index = index)
      functors
  in
  let left =
    List.filter (fun { applies; _ } -> List.exists is_left applies) functors
  in
  match left with
  | [] -> false
  | _ :: _ -> List.compare_lengths left functors = 0 || has_circle left

let header { index; _ } =
  Format.asprintf "module f%d(elem : common::Any) : common::Any" index

let functor_text ({ file; applies; _ } as functor_) =
  let application i (other, index) =
    let path =
      if other = file then Format.asprintf "f%d" index
      else Format.asprintf "%s::f%d" (module_ other) index
    in
    Format.asprintf "    module k%d = %s(elem);" i path
  in
  String.concat "\n"
    ([ header functor_ ^ " {" ]
    @ List.mapi application applies
    @ [ "    type Key = elem::Key;"; ""; "    int go() { return 1; }"; "}"; "" ]
    )

let files (count, functors) =
  let in_file file =
    let own = List.filter (fun functor_ -> functor_.file = file) functors in
    let includes =
      List.init count Fun.id
      |> List.filter (fun other -> other <> file)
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
  List.concat_map in_file (List.init count Fun.id)

let common = {|module type Any {
    type Key;
    int go();
}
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
  [%expect {| 152 without a circle, 48 with one |}]
