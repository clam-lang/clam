(* Functors in module types, and in the parameters of other functors:

     sigs.clm     module type S0 {
                      module f0(elem : common::Any) : { type T; int go(); };
                  }
     lib0.clm     module f0(elem : common::Any) { type T = elem::Key*; ... }
     app0.clm     module app(c0 : sigs::S0, elem : common::Any) {
                      module pick = c0::f0;
                      module again = c0;
                      module m0 = c0::f0(elem);
                      module m1 = pick(x);
                      type T = struct { m0::T* to; };
                      ...
                  }
     main.clm     module sealed : sigs::S0 = lib0;
                  module a0 = app0::app(lib0, x);
                  module a1 = app0::app(sealed, x);
                  module a2 = a0::pick(y);

   A library `lib1` can apply the functors of `lib0`, and an `app1` can give its
   own parameter to `app0`. *)

open Twin
open Choice

(* A functor that a module type declares. *)
type declared = { name : string; has_pointer : bool; has_module : bool }
type module_type = { signature : path; functors : declared list }

(* What a module has that a functor makes. *)
type made = {
  types : string list;
  modules : (string * made) list;
  applicable : applicable list;  (** by their paths from the module *)
}

(* A functor and what it is applied to before its last argument, which is a
   `common::Any`. *)
and applicable = { path : path; given : path list; makes : made }

type library = { at : path; has : module_type }

let any = [ "common"; "Any" ]
let numbered letter i = Format.asprintf "%s%d" letter i
let some random count make = List.init (below random count) make
let bind name is = Module { name; is }

let specification { name; has_pointer; has_module } =
  Some_functor
    {
      name;
      parameters = [ { name = "elem"; module_type = any } ];
      makes =
        ([ Some_type "T"; Some_go ]
        @ (if has_pointer then [ Some_type "P" ] else [])
        @
        if has_module then [ Some_module { name = "sub"; module_type = any } ]
        else []);
    }

let module_types random =
  List.init
    (1 + below random 3)
    (fun i ->
      let functors =
        List.init
          (1 + below random 2)
          (fun k ->
            {
              name = numbered "f" k;
              has_pointer = happens random ~percent:35;
              has_module = happens random ~percent:60;
            })
      in
      { signature = [ "sigs"; numbered "S" i ]; functors })

(* The functors of the module [at], as its module type shows them. *)
let functors_of { at; has = { functors; _ } } =
  List.map
    (fun { name; has_pointer; has_module } ->
      {
        path = at @ [ name ];
        given = [];
        makes =
          {
            types = "T" :: (if has_pointer then [ "P" ] else []);
            modules =
              (if has_module then
                 [
                   ("sub", { types = [ "Key" ]; modules = []; applicable = [] });
                 ]
               else []);
            applicable = [];
          };
      })
    functors

let with_module_type libraries { signature; _ } =
  List.filter
    (fun { has; _ } -> List.equal String.equal has.signature signature)
    libraries

(* A functor of an `app0.clm`, with the module types of its parameters. *)
type app = { functor_ : path; takes : module_type list; result : made }

(* [app] with one of [libraries] for each of its parameters but the last one, if
   there are such libraries. *)
let with_libraries random libraries { functor_; takes; result } =
  let choices = List.map (with_module_type libraries) takes in
  if List.exists List.is_empty choices then None
  else
    let given = List.map (fun some -> (one_of random some).at) choices in
    Some { path = functor_; given; makes = result }

let apply { path; given; makes = _ } argument =
  Applied { functor_ = path; arguments = given @ [ argument ] }

let outside random = [ one_of random [ "x"; "y"; "z" ] ]

let argument random =
  if happens random ~percent:50 then [ "elem" ] else outside random

let own_type random modules =
  match modules with
  | _ :: _ when happens random ~percent:50 ->
      let name, _ = one_of random modules in
      one_of random
        [
          Same_type [ name; "T" ];
          Pointer_to [ name; "T" ];
          Struct_with_pointer_to [ name; "T" ];
        ]
  | _ ->
      one_of random
        [
          Pointer_to [ "elem"; "Key" ]; Struct_with_pointer_to [ "elem"; "Key" ];
        ]

(* Applications in a body, by the names of the modules that they make. *)
let applied random modules =
  List.map
    (fun (name, applicable) -> bind name (apply applicable (argument random)))
    modules

let library_functor random ~callable
    ({ name; has_pointer; has_module } : declared) =
  let modules =
    match callable with
    | [] -> []
    | _ :: _ ->
        some random 3 (fun i -> (numbered "r" i, one_of random callable))
  in
  Functor
    {
      name;
      parameters = [ { name = "elem"; module_type = any } ];
      body =
        (applied random modules
        @ [
            Type { name = "T"; is = own_type random modules };
            Go (List.map (fun (name, _) -> [ name ]) modules @ [ [ "elem" ] ]);
          ]
        @ (if has_pointer then
             [ Type { name = "P"; is = Pointer_to [ "elem"; "Key" ] } ]
           else [])
        @ if has_module then [ bind "sub" (At (argument random)) ] else []);
    }

(* What a library has for the functors of its module type. One can be that of an
   earlier library, by another name. *)
let library_body random ~callable ~same { functors; _ } =
  List.map
    (fun (declared : declared) ->
      match same with
      | _ :: _ when happens random ~percent:25 ->
          bind declared.name (At ((one_of random same).at @ [ declared.name ]))
      | _ -> library_functor random ~callable declared)
    functors

(* Every module that is in the module [at], and itself. *)
let rec all_in (at, ({ modules; _ } as made)) =
  (at, made)
  :: List.concat_map (fun (name, made) -> all_in (at @ [ name ], made)) modules

let app random ~module_types ~libraries ~apps file =
  let takes =
    List.init (1 + below random 2) (fun _ -> one_of random module_types)
  in
  let parameters =
    List.mapi (fun i has -> { at = [ numbered "c" i ]; has }) takes
  in
  let again =
    if happens random ~percent:30 then
      let { at; has } = one_of random parameters in
      Some (at, { at = [ "again" ]; has })
    else None
  in
  let of_parameters =
    List.concat_map functors_of
      (parameters @ List.map snd (Option.to_list again))
  in
  let pick =
    if happens random ~percent:35 then
      let of_ = one_of random of_parameters in
      Some (of_.path, { of_ with path = [ "pick" ] })
    else None
  in
  let shown_functors =
    List.concat_map functors_of (List.map snd (Option.to_list again))
    @ List.map snd (Option.to_list pick)
  in
  let callable =
    let of_apps () =
      List.filter_map (with_libraries random (parameters @ libraries)) apps
    in
    of_parameters @ of_parameters @ shown_functors @ of_apps () @ of_apps ()
    @ of_apps ()
  in
  let modules =
    List.init
      (1 + below random 3)
      (fun i -> (numbered "m" i, one_of random callable))
  in
  let inside =
    List.concat_map
      (fun (name, { makes; _ }) -> all_in ([ name ], makes))
      modules
  in
  let deepest =
    let paths = List.map fst inside in
    let depth = List.fold ~init:0 (fun n at -> max n (List.length at)) paths in
    List.filter (fun at -> List.length at = depth) paths
  in
  let type_of_one () = [ fst (one_of random modules); "T" ] in
  let declaration =
    Functor
      {
        name = "app";
        parameters =
          List.map2
            (fun { at; _ } { signature; _ } ->
              { name = String.concat "" at; module_type = signature })
            parameters takes
          @ [ { name = "elem"; module_type = any } ];
        body =
          (List.map (fun (at, _) -> bind "again" (At at)) (Option.to_list again)
          @ List.map (fun (at, _) -> bind "pick" (At at)) (Option.to_list pick)
          @ applied random modules
          @ [
              Type { name = "T"; is = Struct_with_pointer_to (type_of_one ()) };
              Go
                (List.map (fun (name, _) -> [ name ]) modules
                @ List.init 2 (fun _ -> one_of random deepest));
            ]
          @
          if happens random ~percent:20 then
            [
              Converts
                {
                  name = "convert";
                  from = type_of_one ();
                  into = type_of_one ();
                };
            ]
          else []);
      }
  in
  let result =
    {
      types = [ "T" ];
      modules = List.map (fun (name, { makes; _ }) -> (name, makes)) modules;
      applicable = shown_functors;
    }
  in
  (declaration, { functor_ = [ file; "app" ]; takes; result })

type so_far = {
  files : (string * declaration list) list;  (** the last one first *)
  libraries : library list;
  apps : app list;
}

let add_file random module_types ({ files; libraries; apps } as so_far) i =
  if i = 0 || happens random ~percent:45 then
    let file = numbered "lib" i in
    let has = one_of random module_types in
    let callable =
      List.concat_map functors_of libraries
      @ List.filter_map (with_libraries random libraries) apps
    in
    let same = with_module_type libraries has in
    let body = library_body random ~callable ~same has in
    {
      so_far with
      files = (file, body) :: files;
      libraries = { at = [ file ]; has } :: libraries;
    }
  else
    let file = numbered "app" i in
    let declaration, app = app random ~module_types ~libraries ~apps file in
    { so_far with files = (file, [ declaration ]) :: files; apps = app :: apps }

let make random =
  let module_types = module_types random in
  let { files; libraries; apps } =
    List.fold
      ~init:{ files = []; libraries = []; apps = [] }
      (add_file random module_types)
      (List.init (4 + below random 3) Fun.id)
  in
  let sealed = one_of random libraries in
  let libraries = { sealed with at = [ "sealed" ] } :: libraries in
  let of_apps () = List.filter_map (with_libraries random libraries) apps in
  let made =
    List.init
      (2 + below random 3)
      (fun i ->
        let choices =
          match of_apps () with
          | _ :: _ as apps when happens random ~percent:75 -> apps
          | _ -> List.concat_map functors_of libraries
        in
        (numbered "a" i, one_of random choices))
  in
  let by_functors_of_results =
    List.concat_map
      (fun (name, { makes; _ }) ->
        List.map
          (fun ({ path; _ } as shown) -> { shown with path = name :: path })
          makes.applicable)
      made
    |> List.filter (fun _ -> happens random ~percent:50)
    |> List.mapi (fun i functor_ -> (numbered "b" i, functor_))
  in
  let made = made @ by_functors_of_results in
  let inside =
    List.concat_map (fun (name, { makes; _ }) -> all_in ([ name ], makes)) made
  in
  let types =
    List.concat_map
      (fun (at, { types; _ }) -> List.map (fun name -> at @ [ name ]) types)
      inside
  in
  let from = one_of random types in
  (* Two modules with one name in their functor often have the same types. *)
  let into =
    let last_two path =
      List.filteri (fun i _ -> i >= List.length path - 2) path
    in
    let alike =
      List.filter
        (fun path -> List.equal String.equal (last_two path) (last_two from))
        types
    in
    one_of random (if happens random ~percent:60 then alike else types)
  in
  let declares { signature; functors } =
    let name = String.concat "" (List.filteri (fun i _ -> i = 1) signature) in
    Module_type { name; declares = List.map specification functors }
  in
  {
    files = ("sigs", List.map declares module_types) :: List.rev files;
    main =
      Module_with_type
        {
          name = "sealed";
          module_type = sealed.has.signature;
          is = At sealed.at;
        }
      :: List.map
           (fun (name, functor_) -> bind name (apply functor_ (outside random)))
           made
      @ [ Converts { name = "convert"; from; into } ];
    calls = List.init 8 (fun _ -> fst (one_of random inside));
  }

let%expect_test "functors in module types make what OCaml's make" =
  compare_with_ocaml ~count:50 make;
  [%expect {| 27 accepted, 23 rejected |}]
