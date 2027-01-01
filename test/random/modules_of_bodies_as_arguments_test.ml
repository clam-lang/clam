(* Functors whose bodies make modules, and give them to other functors:

     lib.clm      module f0(elem : common::Any) { type T = struct { ... }; ... }
                  module f1(elem : common::Any) {
                      module m0 = f0(elem);
                      module m1 = f0(m0);
                      module f2(elem2 : common::Any) { module m2 = f0(m0); }
                  }
     main.clm     module a0 = lib::f1(x);
                  module a1 = lib::f1(x);
                  module a2 = lib::f0(a0::m0);

   Each program converts between the `T` of two modules. [Meaning] says whether
   that is right, without the compiler, in Clam and in OCaml:

                                    Clam                  OCaml
     a0::m1::T                      f0(f0(x))::T          f0(a0::m0)::T
     a1::m1::T                      f0(f0(x))::T          f0(a1::m0)::T
     a2::T                          f0(f0(x))::T          f0(a0::m0)::T

   In OCaml each name is another module, and so only the first and the third are
   one type. In Clam all three are, as what an application makes is known by the
   functor and its arguments. Where the two differ, it is only because of modules
   that are made in the same way. *)

open Twin
open Choice
module Names = String.Map

let elem name = { name; module_type = [ "common"; "Any" ] }

module Meaning = struct
  (* Which module or application something is, as text. *)
  type identity = { clam : string; ocaml : string }

  let inside { clam; ocaml } name =
    { clam = clam ^ "::" ^ name; ocaml = ocaml ^ "::" ^ name }

  type ty = Int | Long | Pointer of ty | Struct of identity

  type value =
    | Type_is of ty
    | Module_is of module_
    | Parameter_is of module_
    | Another_name of string  (** of a module beside it *)
    | Functor_is of {
        identity : identity;
        parameters : string list;
        body : declaration list;
        sees : value Names.t;
      }

  and module_ = { identity : identity; members : value Names.t }

  let rec find names = function
    | [] -> failwith "an empty path"
    | name :: rest -> (
        match (Names.find name names, rest) with
        | Another_name other, _ -> find names (other :: rest)
        | value, [] -> value
        | (Module_is { members; _ } | Parameter_is { members; _ }), _ :: _ ->
            find members rest
        | (Type_is _ | Functor_is _), _ :: _ ->
            failwith "a path through what is no module")

  let module_at names path =
    match find names path with
    | Module_is module_ | Parameter_is module_ -> module_
    | Type_is _ | Functor_is _ | Another_name _ -> failwith "no module"

  let type_at names path =
    match find names path with
    | Type_is ty -> ty
    | Module_is _ | Parameter_is _ | Functor_is _ | Another_name _ ->
        failwith "no type"

  (* [module_] with another name. In OCaml the modules in it are others too, and in
     Clam they are what they were. *)
  let rec called identity { members; _ } =
    let member name = function
      | Module_is ({ identity = { clam; _ }; _ } as inner) ->
          let { ocaml; _ } = inside identity name in
          Module_is (called { clam; ocaml } inner)
      | (Type_is _ | Another_name _ | Functor_is _ | Parameter_is _) as value ->
          value
    in
    { identity; members = Names.mapi member members }

  (* [module_] with only what `common::Any` declares. *)
  let as_any ({ members; _ } as module_) =
    let is_declared name _ = String.equal name "Key" in
    { module_ with members = Names.filter is_declared members }

  (* What [body] declares. Its structs and functors are in [types_in], and its
     modules in [modules_in]. *)
  let rec declared ~types_in ~modules_in ~sees body =
    let add (sees, members) declaration =
      let with_ name value =
        (Names.add name value sees, Names.add name value members)
      in
      let module_ name m = with_ name (Module_is m) in
      let new_module name m =
        module_ name (called (inside modules_in name) m)
      in
      let another_name name ({ identity = { clam; _ }; _ } as m) =
        let { ocaml; _ } = inside modules_in name in
        module_ name (called { clam; ocaml } m)
      in
      match declaration with
      | Type { name; is = Same_type path } ->
          with_ name (Type_is (type_at sees path))
      | Type { name; is = Pointer_to path } ->
          with_ name (Type_is (Pointer (type_at sees path)))
      | Type { name; is = Struct_with_pointer_to _ } ->
          with_ name (Type_is (Struct (inside types_in name)))
      | Functor { name; parameters; body } ->
          let identity = inside types_in name in
          let parameters =
            List.map (fun ({ name; _ } : parameter) -> name) parameters
          in
          with_ name (Functor_is { identity; parameters; body; sees })
      | Module { name; is = At [ other ] } when Names.mem other members ->
          with_ name (Another_name other)
      | Module { name; is = At path } -> (
          match find sees path with
          | Parameter_is m -> new_module name m
          | Module_is _ | Type_is _ | Functor_is _ | Another_name _ ->
              another_name name (module_at sees path))
      | Module { name; is = Applied { functor_; arguments } } ->
          applied (find sees functor_)
            (List.map (module_at sees) arguments)
            ~ocaml:(inside modules_in name).ocaml
          |> another_name name
      | Module_with_key { name; is } ->
          new_module name (as_any (module_at sees is))
      | Written { name; body; module_type = _ } ->
          let modules_in = inside modules_in name in
          declared ~types_in:(inside types_in name) ~modules_in ~sees body
          |> new_module name
      | Go _ | Converts _ -> (sees, members)
      | Module_type _ | Module_with_type _ | Function _ | Using _ ->
          failwith "a declaration that no program here has"
    in
    let _, members = List.fold ~init:(sees, Names.empty) add body in
    { identity = modules_in; members }

  (* [ocaml] is the path of what is made. *)
  and applied functor_ arguments ~ocaml =
    match functor_ with
    | Functor_is { identity; parameters; body; sees } ->
        let applied which =
          List.map (fun { identity; _ } -> which identity) arguments
          |> String.concat ", "
          |> Format.asprintf "%s(%s)" (which identity)
        in
        let application =
          {
            clam = applied (fun { clam; _ } -> clam);
            ocaml = applied (fun { ocaml; _ } -> ocaml);
          }
        in
        let add sees parameter argument =
          Names.add parameter (Parameter_is (as_any argument)) sees
        in
        declared body ~types_in:application
          ~modules_in:{ application with ocaml }
          ~sees:(List.fold_left2 add sees parameters arguments)
    | Type_is _ | Module_is _ | Parameter_is _ | Another_name _ ->
        failwith "no functor"

  let file name members =
    let identity = { clam = name; ocaml = name } in
    (name, Module_is { identity; members = Names.of_list members })

  let shared =
    Names.of_list
      [
        file "x" [ ("Key", Type_is Int) ];
        file "y" [ ("Key", Type_is Long) ];
        file "z" [ ("Key", Type_is Int) ];
      ]

  let rec is_one which a b =
    match (a, b) with
    | Int, Int | Long, Long -> true
    | Pointer a, Pointer b -> is_one which a b
    | Struct a, Struct b -> String.equal (which a) (which b)
    | (Int | Long | Pointer _ | Struct _), _ -> false
end

let in_file name ~sees body =
  let identity : Meaning.identity = { clam = name; ocaml = name } in
  Meaning.declared body ~types_in:identity ~modules_in:identity ~sees

type kind = Of_module | Of_functor

(* The paths in [names] to each module or functor. *)
let rec paths kind (names : Meaning.value Names.t) =
  Names.bindings names
  |> List.concat_map (fun (name, (value : Meaning.value)) ->
      match (kind, value) with
      | Of_module, Module_is { members; _ } ->
          [ name ] :: List.map (List.cons name) (paths kind members)
      | Of_functor, Module_is { members; _ } ->
          List.map (List.cons name) (paths kind members)
      | Of_module, Another_name _ | Of_functor, Functor_is _ -> [ [ name ] ]
      | Of_module, (Parameter_is _ | Functor_is _ | Type_is _)
      | Of_functor, (Parameter_is _ | Another_name _ | Type_is _) ->
          [])

let name_of_module = function
  | Module { name; _ } | Module_with_key { name; _ } | Written { name; _ } ->
      Some name
  | Module_type _ | Module_with_type _ | Functor _ | Type _ | Go _ | Converts _
  | Function _ | Using _ ->
      None

(* An application of one of the functors in [sees] to some of [modules]. *)
let application random ~sees ~modules =
  let functor_ = one_of random (paths Of_functor sees) in
  let argument _ = one_of random modules in
  match Meaning.find sees functor_ with
  | Functor_is { parameters; _ } ->
      Applied { functor_; arguments = List.map argument parameters }
  | Type_is _ | Module_is _ | Parameter_is _ | Another_name _ ->
      failwith "no functor"

(* The body of a functor with the [parameters]. [prefix] is for the names in it,
   which differ from those around it. *)
let rec body random ~sees ~parameters ~prefix ~depth =
  let parameter = one_of random parameters in
  let key = [ parameter; "Key" ] in
  let item (sees, items) i =
    let name = Format.asprintf "%s%d" prefix i in
    let made = List.filter_map name_of_module items in
    let modules = paths Of_module sees in
    let declaration =
      match below random 12 with
      | 0 ->
          let is = Pointer_to key in
          Written
            {
              name;
              module_type = None;
              body =
                [
                  Type { name = "Key"; is };
                  Type { name = "T"; is };
                  Go
                    (List.init (below random 3) (fun _ -> one_of random modules));
                ];
            }
      | 1 when made <> [] -> Module { name; is = At [ one_of random made ] }
      | 2 -> Module { name; is = At [ parameter ] }
      | (3 | 4) when depth < 2 -> functor_ random ~sees ~name ~depth:(depth + 1)
      | 5 -> Module_with_key { name; is = one_of random modules }
      | _ -> (
          match paths Of_functor sees with
          | [] -> Module { name; is = At [ parameter ] }
          | _ :: _ -> Module { name; is = application random ~sees ~modules })
    in
    let { Meaning.members; _ } =
      (* What is made of these names is only asked for its paths. *)
      let identity : Meaning.identity = { clam = ""; ocaml = "" } in
      Meaning.declared
        (List.rev (declaration :: items))
        ~types_in:identity ~modules_in:identity ~sees
    in
    ( Names.union (fun _ _ inner -> Some inner) sees members,
      declaration :: items )
  in
  let _, items =
    List.fold ~init:(sees, []) item (List.init (1 + below random 4) Fun.id)
  in
  List.rev items

and functor_ random ~sees ~name ~depth =
  let argument = Names.find "x" sees in
  let parameters =
    let first = "e" ^ name in
    if happens random ~percent:30 then [ first; "o" ^ name ] else [ first ]
  in
  let modules =
    body random ~depth ~parameters ~prefix:(name ^ "m")
      ~sees:
        (List.fold ~init:sees
           (fun sees parameter -> Names.add parameter argument sees)
           parameters)
  in
  let made = List.filter_map name_of_module modules in
  let key : path = [ one_of random parameters; "Key" ] in
  let of_one name =
    match made with
    | [] -> Pointer_to key
    | _ :: _ -> Same_type [ one_of random made; name ]
  in
  Functor
    {
      name;
      parameters = List.map elem parameters;
      body =
        modules
        @ [
            Type
              {
                name = "Key";
                is =
                  one_of random
                    [
                      Same_type key;
                      Pointer_to key;
                      Struct_with_pointer_to key;
                      of_one "Key";
                    ];
              };
            Type { name = "T"; is = Struct_with_pointer_to key };
            Go (List.map (fun name -> [ name ]) made);
          ];
    }

type conversion = { from : path; into : path; outcome : expected }

(* Every two types `T` in [sees], and what has to come of a conversion. *)
let conversions sees =
  let types =
    paths Of_module sees
    |> List.filter (fun path ->
        match Meaning.module_at sees path with
        | { members; _ } -> Names.mem "T" members)
    |> List.map (fun path -> path @ [ "T" ])
  in
  let outcome from into =
    let is_one which =
      Meaning.is_one which
        (Meaning.type_at sees from)
        (Meaning.type_at sees into)
    in
    match
      ( is_one (fun { Meaning.clam; _ } -> clam),
        is_one (fun { Meaning.ocaml; _ } -> ocaml) )
    with
    | true, true -> Accepted
    | false, false -> Error "mismatched types"
    | true, false -> Accepted_unlike_ocaml
    | false, true -> failwith "one type in OCaml, and two in Clam"
  in
  List.concat_map
    (fun from ->
      List.filter_map
        (fun into ->
          if from = into then None
          else Some { from; into; outcome = outcome from into })
        types)
    types

(* Each outcome that the program has is as likely. *)
let one_conversion random sees =
  let pairs = conversions sees in
  let with_ expected =
    List.filter (fun { outcome; _ } -> outcome = expected) pairs
  in
  let ones =
    List.map with_ [ Accepted; Error "mismatched types"; Accepted_unlike_ocaml ]
    |> List.filter (function [] -> false | _ :: _ -> true)
  in
  match ones with
  | [] -> None
  | _ :: _ -> Some (one_of random (one_of random ones))

type functors_and_modules = {
  lib : declaration list;
  main : declaration list;
  sees : Meaning.value Names.t;
      (** what the end of [main] sees, with [lib] and the modules that all
          programs have *)
}

let functors_and_modules random =
  let add (sees, declarations) declaration =
    let { Meaning.members; _ } =
      in_file "lib" ~sees:Meaning.shared
        (List.rev (declaration :: declarations))
    in
    ( Names.union (fun _ _ inner -> Some inner) sees members,
      declaration :: declarations )
  in
  let functors random (sees, declarations) i =
    let name = Format.asprintf "f%d" i in
    functor_ random ~sees ~name ~depth:0 |> add (sees, declarations)
  in
  let _, lib =
    List.fold ~init:(Meaning.shared, []) (functors random)
      (List.init (2 + below random 3) Fun.id)
  in
  let lib = List.rev lib in
  let shared =
    Names.add "lib"
      (Meaning.Module_is (in_file "lib" ~sees:Meaning.shared lib))
      Meaning.shared
  in
  let apply (sees, main) i =
    let modules =
      if happens random ~percent:60 then [ [ "x" ] ]
      else
        List.filter
          (function "lib" :: _ -> false | _ -> true)
          (paths Of_module sees)
    in
    let declaration =
      Module
        {
          name = Format.asprintf "a%d" i;
          is = application random ~sees ~modules;
        }
    in
    let main = main @ [ declaration ] in
    let { Meaning.members; _ } = in_file "main" ~sees:shared main in
    (Names.union (fun _ _ inner -> Some inner) shared members, main)
  in
  let sees, main =
    List.fold ~init:(shared, []) apply (List.init (2 + below random 4) Fun.id)
  in
  { lib; main; sees }

(* The modules in what [main] makes. *)
let made { sees; _ } =
  paths Of_module sees
  |> List.filter (function
    | ("x" | "y" | "z" | "lib") :: _ -> false
    | _ -> true)

let file_of_functors lib = { name = "lib"; interface = None; body = lib }

let converts i { from; into; outcome = _ } =
  Converts { name = Format.asprintf "convert%d" i; from; into }

let make random =
  let ({ lib; main; sees } as made_of) = functors_and_modules random in
  let conversion = one_conversion random sees in
  {
    files = [ file_of_functors lib ];
    main = main @ List.mapi converts (Option.to_list conversion);
    calls = List.init 5 (fun _ -> one_of random (made made_of));
    expected =
      Option.fold conversion ~none:Accepted ~some:(fun { outcome; _ } ->
          outcome);
  }

(* Which variables and functions does each module use? Each `go` counts its calls
   and calls those of others, so what it gives depends on all that were called
   before. *)
let make_calls random =
  let ({ lib; main; _ } as made_of) = functors_and_modules random in
  let modules = made made_of in
  {
    files = [ file_of_functors lib ];
    main;
    calls =
      List.init 20 (fun _ -> one_of random modules) @ shuffled random modules;
    expected = Accepted;
  }

(* All conversions of a program at once: those that are right in one, which has
   no error, and those that are wrong in another, which has one for each. So the
   compiler says "one type" exactly where [Meaning] does, and that is the same in
   both directions and through a third type. *)
let check_every_two_types ~count =
  let is_right { outcome; _ } =
    match outcome with
    | Accepted | Accepted_unlike_ocaml -> true
    | Error _ -> false
    | As_ocaml_says -> failwith "[conversions] knows each"
  in
  let check (right, wrong) seed =
    let { lib; main; sees } =
      functors_and_modules (Random.State.make [| seed |])
    in
    let errors_of conversions =
      check_by_clam
        {
          files = [ file_of_functors lib ];
          main = main @ List.mapi converts conversions;
          calls = [];
          expected = As_ocaml_says;
        }
    in
    let rights, wrongs = List.partition is_right (conversions sees) in
    let is_as_expected =
      List.is_empty (errors_of rights)
      && List.equal String.equal (errors_of wrongs)
           (List.map (fun _ -> "mismatched types") wrongs)
    in
    if not is_as_expected then
      Format.printf "seed %d: not as [Meaning] says@." seed;
    (* Counted once, to be printed. *)
    ( right + (List.length [@alert "-slow_search"]) rights,
      wrong + (List.length [@alert "-slow_search"]) wrongs )
  in
  let right, wrong = List.fold ~init:(0, 0) check (List.init count Fun.id) in
  Format.printf "%d right, %d wrong" right wrong

let%expect_test "a module of a functor's body as an argument" =
  compare_with_ocaml ~count:60 make;
  [%expect {| 33 accepted, 27 rejected |}]

let%expect_test "which variables the modules of a functor's body use" =
  compare_with_ocaml ~count:40 make_calls;
  [%expect {| 40 accepted, 0 rejected |}]

let%expect_test "every two types of modules in functors' bodies" =
  (* Few programs have two arguments that are made in the same way in two places. *)
  check_every_two_types ~count:150;
  [%expect {| 2762 right, 23080 wrong |}]
