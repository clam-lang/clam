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
     a0::m1::T                      f0(f1(x)::m0)::T      f0(a0::m0)::T
     a1::m1::T                      f0(f1(x)::m0)::T      f0(a1::m0)::T
     a2::T                          f0(f1(x)::m0)::T      f0(a0::m0)::T

   In OCaml a module of a body is another one in each application, and so only
   the first and the third are one type. In Clam all three are. Where the two
   differ, it is only because of applications with the same arguments. *)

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
    | Another_name of string  (** of a module beside it *)
    | Functor_is of {
        identity : identity;
        parameter : string;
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
        | Module_is { members; _ }, _ :: _ -> find members rest
        | (Type_is _ | Functor_is _), _ :: _ ->
            failwith "a path through what is no module")

  let module_at names path =
    match find names path with
    | Module_is module_ -> module_
    | Type_is _ | Functor_is _ | Another_name _ -> failwith "no module"

  let type_at names path =
    match find names path with
    | Type_is ty -> ty
    | Module_is _ | Functor_is _ | Another_name _ -> failwith "no type"

  (* [module_], as whoever made it calls it. In OCaml the modules in it are others
     too, and in Clam they are what they are in every such application. *)
  let rec called identity { members; _ } =
    let member name = function
      | Module_is ({ identity = { clam; _ }; _ } as inner) ->
          let { ocaml; _ } = inside identity name in
          Module_is (called { clam; ocaml } inner)
      | (Type_is _ | Another_name _ | Functor_is _) as value -> value
    in
    { identity; members = Names.mapi member members }

  (* What [body] declares. Its structs and functors are in [types_in], and its
     modules in [modules_in]. *)
  let rec declared ~types_in ~modules_in ~sees body =
    let add (sees, members) declaration =
      let with_ name value =
        (Names.add name value sees, Names.add name value members)
      in
      let module_ name m =
        with_ name (Module_is (called (inside modules_in name) m))
      in
      match declaration with
      | Type { name; is = Same_type path } ->
          with_ name (Type_is (type_at sees path))
      | Type { name; is = Pointer_to path } ->
          with_ name (Type_is (Pointer (type_at sees path)))
      | Type { name; is = Struct_with_pointer_to _ } ->
          with_ name (Type_is (Struct (inside types_in name)))
      | Functor { name; parameters = [ { name = parameter; _ } ]; body } ->
          let identity = inside types_in name in
          with_ name (Functor_is { identity; parameter; body; sees })
      | Module { name; is = At [ other ] } when Names.mem other members ->
          with_ name (Another_name other)
      | Module { name; is = At path } -> module_ name (module_at sees path)
      | Module { name; is = Applied { functor_; arguments = [ argument ] } } ->
          applied (find sees functor_) (module_at sees argument)
            ~ocaml:(inside modules_in name).ocaml
          |> module_ name
      | Written { name; body; module_type = _ } ->
          let modules_in = inside modules_in name in
          declared ~types_in:(inside types_in name) ~modules_in ~sees body
          |> module_ name
      | Go _ | Converts _ -> (sees, members)
      | Functor _ | Module _ | Module_type _ | Module_with_type _ | Function _
      | Using _ ->
          failwith "a declaration that no program here has"
    in
    let _, members = List.fold ~init:(sees, Names.empty) add body in
    { identity = modules_in; members }

  (* [ocaml] is the path of what is made. *)
  and applied functor_ argument ~ocaml =
    match functor_ with
    | Functor_is { identity; parameter; body; sees } ->
        let application =
          {
            clam = Format.asprintf "%s(%s)" identity.clam argument.identity.clam;
            ocaml =
              Format.asprintf "%s(%s)" identity.ocaml argument.identity.ocaml;
          }
        in
        (* The parameter has what `common::Any` declares. *)
        let members =
          Names.filter (fun name _ -> String.equal name "Key") argument.members
        in
        declared body ~types_in:application
          ~modules_in:{ application with ocaml }
          ~sees:(Names.add parameter (Module_is { argument with members }) sees)
    | Type_is _ | Module_is _ | Another_name _ -> failwith "no functor"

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
      | Of_module, (Functor_is _ | Type_is _)
      | Of_functor, (Another_name _ | Type_is _) ->
          [])

(* The body of a functor with the [parameter]. [prefix] is for the names in it,
   which differ from those around it. *)
let rec body random ~sees ~parameter ~prefix ~depth =
  let key = [ parameter; "Key" ] in
  let item (sees, items) i =
    let name = Format.asprintf "%s%d" prefix i in
    let made =
      List.filter_map
        (function
          | Module { name; _ } | Written { name; _ } -> Some name | _ -> None)
        items
    in
    let declaration =
      match below random 10 with
      | 0 ->
          let is = Pointer_to key in
          Written
            {
              name;
              module_type = None;
              body =
                [ Type { name = "Key"; is }; Type { name = "T"; is }; Go [] ];
            }
      | 1 when made <> [] -> Module { name; is = At [ one_of random made ] }
      | 2 -> Module { name; is = At [ parameter ] }
      | (3 | 4) when depth < 2 ->
          let parameter = Format.asprintf "e%s" name in
          functor_ random ~sees ~name ~parameter ~depth:(depth + 1)
      | _ -> (
          match paths Of_functor sees with
          | [] -> Module { name; is = At [ parameter ] }
          | functors ->
              let functor_ = one_of random functors in
              let argument = one_of random (paths Of_module sees) in
              Module
                { name; is = Applied { functor_; arguments = [ argument ] } })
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

and functor_ random ~sees ~name ~parameter ~depth =
  let argument = Names.find "x" sees in
  let modules =
    body random ~depth ~parameter ~prefix:(name ^ "m")
      ~sees:(Names.add parameter argument sees)
  in
  let made =
    List.filter_map
      (function
        | Module { name; _ } | Written { name; _ } -> Some name | _ -> None)
      modules
  in
  let key : path = [ parameter; "Key" ] in
  let of_one name =
    match made with
    | [] -> Pointer_to key
    | _ :: _ -> Same_type [ one_of random made; name ]
  in
  Functor
    {
      name;
      parameters = [ elem parameter ];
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

(* Two types for a conversion, and what has to come of it. Each outcome that the
   program has is as likely. *)
let conversion random sees =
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
  let pairs =
    List.concat_map
      (fun from ->
        List.filter_map
          (fun into ->
            if from = into then None else Some (from, into, outcome from into))
          types)
      types
  in
  let with_ expected =
    List.filter (fun (_, _, outcome) -> outcome = expected) pairs
  in
  let ones =
    List.map with_ [ Accepted; Error "mismatched types"; Accepted_unlike_ocaml ]
    |> List.filter (function [] -> false | _ :: _ -> true)
  in
  match ones with
  | [] -> None
  | _ :: _ -> Some (one_of random (one_of random ones))

let make random =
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
    functor_ random ~sees ~name ~parameter:(Format.asprintf "e%d" i) ~depth:0
    |> add (sees, declarations)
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
    let functor_ = one_of random (paths Of_functor sees) in
    let argument =
      let made =
        List.concat_map
          (fun (path : path) ->
            match path with "lib" :: _ -> [] | _ -> [ path ])
          (paths Of_module sees)
      in
      if happens random ~percent:60 then [ "x" ] else one_of random made
    in
    let declaration =
      Module
        {
          name = Format.asprintf "a%d" i;
          is = Applied { functor_; arguments = [ argument ] };
        }
    in
    let main = main @ [ declaration ] in
    let { Meaning.members; _ } = in_file "main" ~sees:shared main in
    (Names.union (fun _ _ inner -> Some inner) shared members, main)
  in
  let sees, main =
    List.fold ~init:(shared, []) apply (List.init (2 + below random 4) Fun.id)
  in
  let made =
    paths Of_module sees
    |> List.filter (function
      | ("x" | "y" | "z" | "lib") :: _ -> false
      | _ -> true)
  in
  let conversion = conversion random sees in
  {
    files = [ { name = "lib"; interface = None; body = lib } ];
    main =
      main
      @ (Option.to_list conversion
        |> List.map (fun (from, into, _) ->
            Converts { name = "convert"; from; into }));
    calls = List.init 5 (fun _ -> one_of random made);
    expected =
      Option.fold conversion ~none:Accepted ~some:(fun (_, _, expected) ->
          expected);
  }

let%expect_test "a module of a functor's body as an argument" =
  compare_with_ocaml ~count:60 make;
  [%expect {| 33 accepted, 27 rejected |}]
