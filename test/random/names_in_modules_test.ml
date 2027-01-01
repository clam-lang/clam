(* What a name means in modules that are written in others:

     module m {
         int f() { return 1; }
         module m1 {
             int g() { return 2 + f(); }
             int h() { return 3; }
         }
         module m2 {
             using module m1;
             int f() { return 4 + g() + m1::h(); }
         }
     }

   There are only four names of functions, so they hide each other, and a
   `using` brings some of them too. In Clam a function sees all of the module
   that it is in, and in OCaml only what is above it. So a function is called by its
   name alone only where [in_clam] and [in_ocaml] find the same one, and by its
   path otherwise. *)

open Twin
open Choice

(* No two modules have one name, so [path], which starts at the outermost one, is also how
   a module is told from the others. *)
type item =
  | Has_function of string
  | Has_module of module_
  | Uses of { module_ : module_; written : path }

and module_ = { path : path; items : item list }

(* A body around a function, with the items above the function, the last one
   first. The bodies are in lists with the innermost first. *)
type around = { body : module_; above : item list }

let has { items; _ } name =
  List.exists
    (function
      | Has_function other -> String.equal other name
      | Has_module _ | Uses _ -> false)
    items

let in_ocaml around name =
  let found path = function
    | Has_function other when String.equal other name -> Some (path @ [ name ])
    | Uses { module_; _ } when has module_ name -> Some (module_.path @ [ name ])
    | Has_function _ | Has_module _ | Uses _ -> None
  in
  List.find_map
    (fun { body; above } -> List.find_map (found body.path) above)
    around

let rec in_clam around name =
  match around with
  | [] -> None
  | { body; _ } :: _ when has body name -> Some (body.path @ [ name ])
  | { body; _ } :: rest -> (
      let used =
        List.filter_map
          (function
            | Uses { module_; _ } when has module_ name -> Some module_.path
            | Has_function _ | Has_module _ | Uses _ -> None)
          body.items
      in
      match List.sort_uniq (List.compare String.compare) used with
      | [] -> in_clam rest name
      | [ path ] -> Some (path @ [ name ])
      | _ :: _ :: _ -> None)

(* Each module that is above, with its path from there. *)
let modules_above around =
  let rec below written module_ =
    (written, module_)
    :: List.concat_map
         (function
           | Has_module inner ->
               let name = List.rev inner.path |> List.hd in
               below (written @ [ name ]) inner
           | Has_function _ | Uses _ -> [])
         module_.items
  in
  List.concat_map
    (fun { above; _ } ->
      List.concat_map
        (function
          | Has_module module_ ->
              below [ List.rev module_.path |> List.hd ] module_
          | Has_function _ | Uses _ -> [])
        above)
    around

let names = [ "f"; "g"; "h"; "k" ]

(* [above] has the items so far of each body around, as {!modules_above} wants
   them. The bodies are not whole yet, so only their paths are right. *)
let rec module_ random path around =
  let add items i =
    let body = { path; items } in
    let around = { body; above = items } :: around in
    let choice = below random 10 in
    if choice < 5 then
      let name = one_of random names in
      if has body name then items else Has_function name :: items
    else if choice < 8 && List.compare_length_with path 4 < 0 then
      let name = Format.asprintf "%s%d" (List.rev path |> List.hd) i in
      Has_module (module_ random (path @ [ name ]) around) :: items
    else
      match modules_above around with
      | [] -> items
      | above ->
          let written, module_ = one_of random above in
          Uses { module_; written } :: items
  in
  let items = List.fold ~init:[] add (List.init (2 + below random 4) Fun.id) in
  { path; items = List.rev items }

(* The names that mean one function in both languages. *)
let agreed around =
  let is_agreed name =
    match (in_ocaml around name, in_clam around name) with
    | Some one, Some other -> List.equal String.equal one other
    | (Some _ | None), _ -> false
  in
  List.filter is_agreed names |> List.map (fun name -> [ name ])

(* What a function in the innermost body calls. *)
let calls random around =
  let by_name = agreed around in
  let by_path =
    modules_above around
    |> List.concat_map (fun (written, module_) ->
        List.filter (has module_) names
        |> List.map (fun name -> written @ [ name ]))
  in
  let one () =
    match (by_name, by_path) with
    | [], [] -> []
    | (_ :: _ as only), [] | [], (_ :: _ as only) -> [ one_of random only ]
    | _ :: _, _ :: _ ->
        [
          one_of random
            (if happens random ~percent:70 then by_name else by_path);
        ]
  in
  List.concat_map (fun _ -> one ()) (List.init (below random 3) Fun.id)

let rec declarations random around body =
  let add (above, declared) item =
    let around = { body; above } :: around in
    let declaration =
      match item with
      | Has_function name ->
          Function
            { name; gives = 1 + below random 9; adds = calls random around }
      | Has_module inner ->
          Written
            {
              name = List.rev inner.path |> List.hd;
              module_type = None;
              body = declarations random around inner;
            }
      | Uses { written; _ } -> Using written
    in
    (item :: above, declaration :: declared)
  in
  let above, declared = List.fold ~init:([], []) add body.items in
  let adds = agreed ({ body; above } :: around) in
  List.rev (Function { name = "go"; gives = 0; adds } :: declared)

let rec paths { path; items } =
  path
  :: List.concat_map
       (function
         | Has_module inner -> paths inner | Has_function _ | Uses _ -> [])
       items

let make random =
  let module_ = module_ random [ "m" ] [] in
  let body = declarations random [] module_ in
  {
    files = [];
    main = [ Written { name = "m"; module_type = None; body } ];
    calls = paths module_;
    expected = As_ocaml_says;
  }

let%expect_test "a name in a module means what it does in OCaml" =
  compare_with_ocaml ~count:60 make;
  [%expect {| 60 accepted, 0 rejected |}]
