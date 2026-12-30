(* Functors that apply others, some levels deep and in several files:

     lib0.clm     module f0(elem : common::Any) { type T = struct { ... }; ... }
     lib1.clm     module f1(elem : common::Any) {
                      module m0 = lib0::f0(elem);
                      module m1 = lib0::f0(x);
                      type T = m0::T;
                      ...
                  }
     main.clm     module a0 = lib1::f1(x);
                  module a1 = lib0::f0(x);

   `a0::m0`, `a0::m1` and `a1` count their own calls, and all three have one `T`.
   The program calls some of these modules, and converts between the types of two
   of them. *)

open Twin
open Choice

(* A functor with the modules that its body makes, each with the functor that
   makes it. *)
type functor_ = { path : path; modules : (string * functor_) list }

let elem = { name = "elem"; module_type = [ "common"; "Any" ] }
let argument random = [ one_of random [ "x"; "y"; "z" ] ]

let body random modules =
  let declared (name, argument, { path; _ }) =
    Module { name; is = Applied { functor_ = path; arguments = [ argument ] } }
  in
  let type_ =
    match modules with
    | _ :: _ when happens random ~percent:40 ->
        let name, _, _ = one_of random modules in
        Same_type [ name; "T" ]
    | _ -> Struct_with_pointer_to [ "elem"; "Key" ]
  in
  List.map declared modules
  @ [
      Type { name = "T"; is = type_ };
      Go (List.map (fun (name, _, _) -> [ name ]) modules);
    ]

(* The functors `f0`, `f1` and so on, each applying some of those before it. *)
let functors random ~files count =
  let add functors i =
    let file = Format.asprintf "lib%d" (i * files / count) in
    let modules =
      if i = 0 then []
      else
        List.init (below random 4) (fun k ->
            let argument =
              if happens random ~percent:60 then [ "elem" ] else argument random
            in
            let _, _, applied = one_of random functors in
            (Format.asprintf "m%d" k, argument, applied))
    in
    let name = Format.asprintf "f%d" i in
    let declaration =
      Functor { name; parameters = [ elem ]; body = body random modules }
    in
    let modules =
      List.map (fun (name, _, functor_) -> (name, functor_)) modules
    in
    (file, declaration, { path = [ file; name ]; modules }) :: functors
  in
  List.fold ~init:[] add (List.init count Fun.id) |> List.rev

(* In its own file, `lib1::f3` is `f3`. *)
let seen_in file = function
  | first :: rest when first = file -> rest
  | path -> path

let rec declaration_in file = function
  | Module { name; is = Applied { functor_; arguments } } ->
      let functor_ = seen_in file functor_ in
      Module { name; is = Applied { functor_; arguments } }
  | Functor ({ body; _ } as functor_) ->
      Functor { functor_ with body = List.map (declaration_in file) body }
  | declaration -> declaration

(* A module that is made in the application [name] of [functor_], or itself. *)
let rec module_in random name { modules; _ } =
  match modules with
  | _ :: _ when happens random ~percent:60 ->
      let inner, functor_ = one_of random modules in
      name @ module_in random [ inner ] functor_
  | _ -> name

let make random =
  let count = 3 + below random 5 in
  let files = 1 + below random 3 in
  let functors = functors random ~files count in
  let in_file i =
    let name = Format.asprintf "lib%d" i in
    let body =
      List.filter_map
        (fun (file, declaration, _) ->
          if String.equal file name then Some (declaration_in name declaration)
          else None)
        functors
    in
    { name; interface = None; body }
  in
  let applications =
    List.init
      (2 + below random 3)
      (fun i ->
        let _, _, functor_ = one_of random functors in
        (Format.asprintf "a%d" i, functor_))
  in
  let made () =
    let name, functor_ = one_of random applications in
    module_in random [ name ] functor_
  in
  {
    files = List.init files in_file;
    main =
      List.map
        (fun (name, { path; _ }) ->
          let argument =
            if happens random ~percent:70 then [ "x" ] else [ "y" ]
          in
          Module
            { name; is = Applied { functor_ = path; arguments = [ argument ] } })
        applications
      @ [
          Converts
            {
              name = "convert";
              from = made () @ [ "T" ];
              into = made () @ [ "T" ];
            };
        ];
    calls = List.init 8 (fun _ -> made ());
    expected = As_ocaml_says;
  }

let%expect_test "what functors make in each other is what OCaml's make" =
  compare_with_ocaml ~count:40 make;
  [%expect {| 12 accepted, 28 rejected |}]
