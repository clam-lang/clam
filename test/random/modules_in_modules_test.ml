(* Modules that are written in others and in functors, some with a module type, and
   some in a file of their own:

     module x0 {
         module type S {
             type Key;
             int go();
             module x1 : common::Any;
         }
         module x1 : common::Any { type Key = x::Key; ... }
         module x2 : S {
             module x1 { ... }
             module x3 = f0(x1);
             ...
         }
         ...
     }

   Each has a `Key`, a `T` and a `go`, which calls that of some modules that it
   sees. A module can have the name of one around it. The program calls some of
   the modules.

   The generator knows which types are the same: those of an alias, and those of
   two applications to one argument. Most programs convert between such types, and
   have to be accepted. The others have one mistake, and Clam has to say which.

   OCaml accepts three things that Clam does not, and they are not made here:

   - a module whose `Key` is abstract, as the argument of a functor
   - a module that the body of a functor makes, as an argument in there
   - a name that a body uses for something around it, and then declares itself *)

open Twin
open Choice

type id = int

(* A module that can be an argument. An alias of one is the same. *)
type argument_id = File of string | Written_at of id | Parameter_of of id

(* What a type is. A new one that the body of a functor makes, by a struct or a
   module type that hides what it is, is another one for each argument. *)
type type_id =
  | Int
  | Long
  | Key_of_parameter of id
  | New of { id : id; arguments : argument_id list }

(* Whether the size of a type is known where the program names it. *)
type size = Known | Hidden
type known_type = { type_id : type_id; size : size }

(* Whether a module can be the argument of a functor. A parameter can, but another
   name for it can't. *)
type argument = Always of argument_id | Under_this_name of argument_id | Never

(* What the program knows of a module that it can name. *)
type known = {
  argument : argument;  (** if the size of its `Key` is known too *)
  types : (string * known_type) list;
  inside : (string * known) list;
  functors : (string * functor_) list;
  hides : string list;  (** the modules in it that its module type leaves out *)
}

and functor_ = { id : id; made : known }

type scope = {
  modules : (string * known) list;  (** the innermost first *)
  own_functors : (string * functor_) list;
  parameters : id list;  (** of the functors around, by the functor *)
  depth : int;
}

let any = [ "common"; "Any" ]
let new_id random = Random.State.bits random

let new_type random { parameters; _ } =
  let arguments = List.map (fun id -> Parameter_of id) parameters in
  New { id = new_id random; arguments }

let only_any random scope =
  {
    argument = Never;
    types = [ ("Key", { type_id = new_type random scope; size = Hidden }) ];
    inside = [];
    functors = [];
    hides = [];
  }

(* `x`, `y`, `z`, or a parameter. *)
let with_key argument type_id =
  {
    argument;
    types = [ ("Key", { type_id; size = Known }) ];
    inside = [];
    functors = [];
    hides = [];
  }

(* What the functor makes with the argument [given], whose `Key` is [key]. *)
let rec applied { id; made } ~given ~key =
  let argument = function
    | Parameter_of parameter when parameter = id -> given
    | (File _ | Written_at _ | Parameter_of _) as other -> other
  in
  let type_ ({ type_id; _ } as known_type) =
    match type_id with
    | Key_of_parameter parameter when parameter = id ->
        { known_type with type_id = key }
    | New { id; arguments } ->
        {
          known_type with
          type_id = New { id; arguments = List.map argument arguments };
        }
    | Int | Long | Key_of_parameter _ -> known_type
  in
  let in_names f = List.map (fun (name, known) -> (name, f known)) in
  {
    argument = Never;
    types = in_names type_ made.types;
    inside =
      in_names
        (fun inner -> applied { id; made = inner } ~given ~key)
        made.inside;
    functors = [];
    hides = made.hides;
  }

(* Each module that a path can name, in [modules] or inside one of them. *)
let rec paths modules =
  List.concat_map
    (fun (name, module_) ->
      ([ name ], module_)
      :: List.map
           (fun (path, inner) -> (name :: path, inner))
           (paths module_.inside))
    modules

(* A name that an inner scope gave to something else is of no use outside it. *)
let visible scope =
  List.fold ~init:[]
    (fun seen ((name, _) as module_) ->
      if List.exists (fun (other, _) -> String.equal name other) seen then seen
      else module_ :: seen)
    scope.modules
  |> List.rev |> paths

let functors scope =
  let inside (path, { functors; _ }) =
    List.map (fun (name, functor_) -> (path @ [ name ], functor_)) functors
  in
  List.map (fun (name, functor_) -> ([ name ], functor_)) scope.own_functors
  @ List.concat_map inside (visible scope)

let a_path random scope =
  let path, _ = one_of random (visible scope) in
  path

let types scope =
  visible scope
  |> List.concat_map (fun (path, { types; _ }) ->
      List.map (fun (name, known_type) -> (path @ [ name ], known_type)) types)

(* What `Key` or `T` is in a body, and what the program knows of it there. *)
let definition random scope ~percent_same =
  let path, { types; _ } = one_of random (visible scope) in
  let name, known_type = one_of random types in
  let path = path @ [ name ] in
  if happens random ~percent:percent_same then (Same_type path, known_type)
  else
    ( Struct_with_pointer_to path,
      { type_id = new_type random scope; size = Known } )

(* A path to an argument, what it is, and what its `Key` is. *)
let arguments scope =
  let as_argument (path, { argument; types; _ }) =
    let key =
      List.find_map
        (function
          | "Key", { type_id; size = Known } -> Some type_id | _ -> None)
        types
    in
    match (argument, key) with
    | (Always id | Under_this_name id), Some key -> Some (path, id, key)
    | Never, _ | _, None -> None
  in
  visible scope |> List.filter_map as_argument

(* Two types of the program that are the same, or that are not. *)
let two_types random scope ~same =
  let types = types scope in
  let from, { type_id; _ } = one_of random types in
  types
  |> List.filter (fun (path, (other : known_type)) ->
      Bool.equal (other.type_id = type_id) same && path <> from)
  |> function
  | [] -> None
  | others ->
      let into, _ = one_of random others in
      Some (from, into)

let converts random scope name =
  two_types random scope ~same:true
  |> Option.map (fun (from, into) -> Converts { name; from; into })

(* An alias, or an application of a functor. *)
let bound random scope name =
  match functors scope with
  | _ :: _ as functors when happens random ~percent:50 ->
      let functor_, known = one_of random functors in
      let path, given, key = one_of random (arguments scope) in
      ( Module { name; is = Applied { functor_; arguments = [ path ] } },
        applied known ~given ~key )
  | _ ->
      let path, module_ = one_of random (visible scope) in
      let argument =
        match module_.argument with
        | Always _ as argument -> argument
        | Under_this_name _ | Never -> Never
      in
      (Module { name; is = At path }, { module_ with argument })

(* What a body declares, and the module that it is. *)
let rec body random scope =
  let hiding =
    if scope.depth > 0 && happens random ~percent:20 then
      match
        List.filter (fun (name, _) -> String.length name > 1) scope.modules
      with
      | [] -> None
      | outer ->
          let name, _ = one_of random outer in
          Some (name, bound random scope name)
    else None
  in
  let start =
    match hiding with
    | None -> (scope, [], [])
    | Some (name, (declaration, module_)) ->
        ( { scope with modules = (name, module_) :: scope.modules },
          [ (name, module_) ],
          [ declaration ] )
  in
  let count = if scope.depth >= 3 then below random 2 else 1 + below random 3 in
  (* A random scope has a few functors. *)
  let around = (List.length [@alert "-slow_search"]) scope.own_functors in
  let add (scope, own, declared) i =
    let name = Format.asprintf "m%d%d" scope.depth i in
    let choice = below random 10 in
    if choice < 2 then
      let declaration, functor_ = functor_ random scope ("f" ^ name) in
      (with_functor scope ("f" ^ name) functor_, own, declared @ [ declaration ])
    else
      let declarations, module_ =
        if choice < 5 then
          let declaration, module_ = bound random scope name in
          ([ declaration ], module_)
        else written random scope name
      in
      ( { scope with modules = (name, module_) :: scope.modules },
        own @ [ (name, module_) ],
        declared @ declarations )
  in
  let scope, own, declared =
    List.fold ~init:start add (List.init count Fun.id)
  in
  let key, known_key = definition random scope ~percent_same:80 in
  let t, known_t = definition random scope ~percent_same:40 in
  let calls = List.init (below random 3) (fun _ -> a_path random scope) in
  let converts =
    if happens random ~percent:30 then converts random scope "convert" else None
  in
  ( declared
    @ [ Type { name = "Key"; is = key }; Type { name = "T"; is = t }; Go calls ]
    @ Option.to_list converts,
    {
      argument =
        (match scope.parameters with
        | [] -> Always (Written_at (new_id random))
        | _ :: _ -> Never);
      types = [ ("Key", known_key); ("T", known_t) ];
      inside = own;
      functors =
        (* A random scope has a few functors. *)
        (let count =
           (List.length [@alert "-slow_search"]) scope.own_functors - around
         in
         List.filteri (fun i _ -> i < count) scope.own_functors);
      hides = [];
    } )

and with_functor scope name functor_ =
  { scope with own_functors = (name, functor_) :: scope.own_functors }

(* `module name { ... }`, or `module name : S { ... }` after what declares `S`. *)
and written random scope name =
  let inside = { scope with depth = scope.depth + 1 } in
  let body, module_ = body random inside in
  match below random 10 with
  | 0 | 1 ->
      ( [ Written { name; module_type = Some any; body } ],
        {
          (only_any random scope) with
          hides = List.map (fun (name, _) -> name) module_.inside;
        } )
  | 2 | 3 | 4 ->
      let type_name = "S" ^ name in
      let shown, hidden =
        List.partition (fun _ -> happens random ~percent:60) module_.inside
      in
      let declares =
        [ Some_type "Key"; Some_type "T"; Some_go ]
        @ List.map
            (fun (name, _) -> Some_module { name; module_type = any })
            shown
      in
      let is_hidden name =
        (name, { type_id = new_type random scope; size = Hidden })
      in
      ( [
          Module_type { name = type_name; declares };
          Written { name; module_type = Some [ type_name ]; body };
        ],
        {
          argument = Never;
          types = List.map is_hidden [ "Key"; "T" ];
          inside =
            List.map (fun (name, _) -> (name, only_any random scope)) shown;
          functors = [];
          hides = List.map (fun (name, _) -> name) hidden;
        } )
  | _ -> ([ Written { name; module_type = None; body } ], module_)

and functor_ random scope name =
  let id = new_id random in
  let parameter =
    with_key (Under_this_name (Parameter_of id)) (Key_of_parameter id)
  in
  let inside =
    {
      scope with
      modules = ("e", parameter) :: scope.modules;
      parameters = id :: scope.parameters;
      depth = scope.depth + 1;
    }
  in
  let body, made = body random inside in
  ( Functor { name; parameters = [ { name = "e"; module_type = any } ]; body },
    { id; made } )

(* A declaration that is wrong in [scope], with the error that it gets. *)
let mistake random scope =
  let name = "wrong" in
  let of_two_types () =
    two_types random scope ~same:false
    |> Option.map (fun (from, into) ->
        (Converts { name; from; into }, "mismatched types"))
  in
  let of_hidden_module () =
    visible scope
    |> List.concat_map (fun (path, { hides; _ }) ->
        List.map (fun hidden -> (path, hidden)) hides)
    |> function
    | [] -> None
    | hidden ->
        let path, inner = one_of random hidden in
        Some
          ( Module { name; is = At (path @ [ inner ]) },
            Format.asprintf "cannot find module `%s` in module" inner )
  in
  let of_missing_function () =
    let key, _ = definition random scope ~percent_same:80 in
    Some
      ( Written
          {
            name;
            module_type = Some any;
            body = [ Type { name = "Key"; is = key } ];
          },
        "module does not have everything that its module type declares" )
  in
  let of_unknown_module () =
    Some
      ( Module { name; is = At [ "missing" ] },
        "cannot find module `missing` in this scope" )
  in
  let all =
    [ of_two_types; of_hidden_module; of_missing_function; of_unknown_module ]
  in
  (* There are four kinds of mistake. *)
  let first = below random ((List.length [@alert "-slow_search"]) all) in
  List.filteri (fun i _ -> i >= first) all @ all
  |> List.find_map (fun make -> make ())
  |> Option.get

(* The mistake can be in the body of a module or a functor that nothing uses. *)
let around_mistake random declaration =
  match below random 3 with
  | 0 -> declaration
  | 1 -> Written { name = "holder"; module_type = None; body = [ declaration ] }
  | _ ->
      Functor
        {
          name = "holder";
          parameters = [ { name = "e"; module_type = any } ];
          body = [ declaration ];
        }

let make random =
  let scope =
    {
      modules =
        [
          ("x", with_key (Always (File "x")) Int);
          ("y", with_key (Always (File "y")) Long);
          ("z", with_key (Always (File "z")) Int);
        ];
      own_functors = [];
      parameters = [];
      depth = 0;
    }
  in
  let scope, files =
    if happens random ~percent:35 then
      let declared, module_ = body random scope in
      ( { scope with modules = ("lib", module_) :: scope.modules },
        [ { name = "lib"; interface = None; body = declared } ] )
    else (scope, [])
  in
  let add (scope, declared) i =
    let name = Format.asprintf "m%d" i in
    if happens random ~percent:30 then
      let declaration, functor_ = functor_ random scope ("f" ^ name) in
      (with_functor scope ("f" ^ name) functor_, declared @ [ declaration ])
    else
      let declarations, module_ =
        if happens random ~percent:30 then
          let declaration, module_ = bound random scope name in
          ([ declaration ], module_)
        else written random scope name
      in
      ( { scope with modules = (name, module_) :: scope.modules },
        declared @ declarations )
  in
  let scope, declared = List.fold ~init:(scope, []) add (List.init 5 Fun.id) in
  let converts =
    List.init 4 (fun i -> converts random scope (Format.asprintf "convert%d" i))
    |> List.filter_map Fun.id
  in
  let wrong, expected =
    if happens random ~percent:30 then
      let declaration, message = mistake random scope in
      ([ around_mistake random declaration ], Error message)
    else ([], Accepted)
  in
  {
    files;
    main = declared @ converts @ wrong;
    calls = List.init 8 (fun _ -> a_path random scope);
    expected;
  }

let%expect_test "modules that are written in others are what OCaml's are" =
  compare_with_ocaml ~count:60 make;
  [%expect {| 36 accepted, 24 rejected |}]
