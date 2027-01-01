(* Aliases in the module type of a parameter:

     module type Holds {
         module m0 : common::Any;
         module m1 = m0;             a module of its own in a parameter, whose
     }                               types are those of `m0`
     module use(e : Holds) { module b0 = e::m1; ... }
     module u = use(h);

   The argument `h` can have aliases in other places than `Holds`. A functor
   applied to two of all these modules tells whether they are the same one. *)

open Twin
open Choice

let any = [ "common"; "Any" ]
let member i = Format.asprintf "m%d" i
let binding i = Format.asprintf "b%d" i
let outside random = [ one_of random [ "x"; "x"; "y"; "z"; "z" ] ]

(* One of the members before the one with this number, most often the last, so
   that there are aliases of aliases. *)
let alias_target random i =
  member (if happens random ~percent:60 then i - 1 else below random i)

(* `m0` is always declared, so that there is something to be an alias of. *)
let holds random count =
  let specification i : specification =
    match Random.State.int random 10 with
    | n when i > 0 && n < 5 ->
        Same_module { name = member i; is = [ alias_target random i ] }
    | n when i > 0 && n < 7 ->
        Same_module { name = member i; is = outside random }
    | _ -> Some_module { name = member i; module_type = any }
  in
  Module_type { name = "Holds"; declares = List.init count specification }

let argument random count =
  List.init count (fun i ->
      let is =
        if i > 0 && happens random ~percent:40 then [ alias_target random i ]
        else outside random
      in
      Module { name = member i; is = At is })

(* What `b0`, `b1` and so on are in the body, and those that have a `go`. *)
let bindings random ~members count =
  List.init count (fun i ->
      match Random.State.int random 10 with
      | n when i > 0 && n < 3 -> [ binding (below random i) ]
      | n when n < 4 -> [ "e" ]
      | _ -> [ "e"; member (below random members) ])

let rec has_go bindings i =
  (* A random program has a few bindings. *)
  match (List.nth [@alert "-slow_search"]) bindings i with
  | [ "e" ] -> false
  | [ name ] -> has_go bindings (int_of_string (String.drop 1 name))
  | _ -> true

let make random =
  let members = 2 + below random 3 in
  let bindings = bindings random ~members (1 + below random 3) in
  let in_parameter = List.init members (fun i -> [ "e"; member i ]) in
  (* A random program has a few bindings. *)
  let named =
    List.init ((List.length [@alert "-slow_search"]) bindings) (fun i ->
        [ binding i ])
  in
  let callable = List.filteri (fun i _ -> has_go bindings i) named in
  let module_ name is = Module { name; is } in
  let use =
    Functor
      {
        name = "use";
        parameters = [ { name = "e"; module_type = [ "Holds" ] } ];
        body =
          List.mapi (fun i is -> module_ (binding i) (At is)) bindings
          @ [ Go (in_parameter @ callable) ];
      }
  in
  let cell =
    Functor
      {
        name = "cell";
        parameters = [ { name = "elem"; module_type = any } ];
        body =
          [ Type { name = "T"; is = Struct_with_pointer_to [ "elem"; "Key" ] } ];
      }
  in
  let argument_of_cell () =
    one_of random
      ([ [ "x" ]; [ "y" ]; [ "z" ] ]
      @ List.init members (fun i -> [ "h"; member i ])
      @ List.map (fun at -> "u" :: at) callable)
  in
  let applied functor_ argument =
    Applied { functor_ = [ functor_ ]; arguments = [ argument ] }
  in
  let comparison =
    if happens random ~percent:60 then
      [
        module_ "ca" (applied "cell" (argument_of_cell ()));
        module_ "cb" (applied "cell" (argument_of_cell ()));
        Converts
          { name = "convert"; from = [ "ca"; "T" ]; into = [ "cb"; "T" ] };
      ]
    else []
  in
  {
    files = [ { name = "h"; interface = None; body = argument random members } ];
    main =
      [ holds random members; use; cell; module_ "u" (applied "use" [ "h" ]) ]
      @ comparison;
    calls = [ [ "u" ] ];
    expected = As_ocaml_says;
  }

let%expect_test "aliases in a parameter are what they are in OCaml" =
  compare_with_ocaml ~count:60 make;
  [%expect {| 23 accepted, 37 rejected |}]
