(* Functors that a `.clmi` declares, with definitions that are often wrong:

     coll.clmi   module f(elem : P, other : P2<Key = elem::Key>) : R;
     coll.clm    module f(e : Q, o : Q2) : W { ... }
                 module mine = f(ints, ints);
     user.clm    module a = coll::f(ints, ints);
     main.clm    module a = coll::f(ints, ints);

   `Q` asks for less than `P`, or for more. `W` and the body have less than `R`,
   or more, or another type. Both files then use what the functor made, and so
   can expect too much: `mine` has what `W` shows, and `a` what `R` shows. The
   types of `mine` and `user::a` are the same ones in `coll.clm`, however little
   `R` shows of them.

   `R` and `W` have a name, or are written in the header of the functor. Only
   there can a struct have a type of a parameter in it, and then the body inherits
   that struct, with what `Q` calls the type.

   [Rules] says which programs are right, from the rules in `SPEC.md` and without
   the code of the compiler. They are the rules of OCaml: `ocamlc` agrees on
   40000 of these programs, written in OCaml, where the body writes again what it
   inherits. *)

(** What is in a functor's parameters, its result or its body. *)
module Program = struct
  type position = First | Second

  type ty =
    | Int
    | Bool
    | Of_parameter of { parameter : position; name : string }
        (** `elem::Key` in the `.clmi`, `e::Key` here *)
    | Own of string  (** `Cell`, a type of the same module type or body *)

  type 'type_ member = Pointer_to of 'type_ | Value_of of 'type_

  let map_member f = function
    | Pointer_to ty -> Pointer_to (f ty)
    | Value_of ty -> Value_of (f ty)

  type definition =
    | Alias of ty
    | Struct of ty member list
        (** [struct { int count; T* m0; U m1; }], and no type of the same module
            type but in a parameter *)

  (** The name of an item in a module of a parameter is as `inner::T`. *)
  type item =
    | Type of { name : string; definition : definition option }
    | Function of { name : string; params : ty list }
        (** `int name(T* p0, U* p1)` *)

  (** What a file does with a module that the functor made. *)
  type use =
    | Converts of { from : ty; into : ty }
        (** [T* f(U* x) { return x; }], where [Own] is of that module *)
    | Calls of { function_ : string; argument : ty }
    | Reads_member of string  (** `count` of the struct *)
    | Meets of string
        (** [mine::Cell* f(user::a::Cell* x) { return x; }], for a type that
            both have *)

  type parameters = { first : item list; second : item list option }

  type module_type = {
    items : item list;  (** with what is given to it *)
    is_in_header : bool;
  }

  type t = {
    declared_parameters : parameters;  (** `P` and `P2` *)
    parameters : parameters;  (** `Q` and `Q2` *)
    declared : module_type;  (** `R` *)
    shown : module_type option;  (** `W` *)
    body : item list;
    uses_here : use list;
    uses_elsewhere : use list;
  }
end

open Program

(* What the compiler has to say of a program, and nothing of how it finds it. *)
module Rules = struct
  (** A type once each name is followed to what it stands for. *)
  type real =
    | Int
    | Bool
    | Opaque of string
    | Struct of { name : string; members : real member list }

  type view = { types : real String.Map.t; functions : real list String.Map.t }

  exception Wrong

  let get name map =
    match String.Map.find_opt name map with
    | Some found -> found
    | None -> raise Wrong

  let in_parameter parameter name =
    (match parameter with First -> "first::" | Second -> "second::") ^ name

  (* [parameters] has the types of both, by [in_parameter]. [struct_] says what a
     struct of these items is, and [opaque] what a type with no definition is. *)
  let view ~parameters ~opaque ~struct_ items =
    let own =
      List.filter_map
        (function
          | Type { name; definition } -> Some (name, definition)
          | Function _ -> None)
        items
      |> String.Map.of_list
    in
    let rec real : ty -> real = function
      | Int -> Int
      | Bool -> Bool
      | Of_parameter { parameter; name } ->
          get (in_parameter parameter name) parameters
      | Own name -> (
          match get name own with
          | Some (Alias ty) -> real ty
          | Some (Struct members) ->
              struct_ name (List.map (map_member real) members)
          | None -> opaque name)
    in
    {
      types = String.Map.mapi (fun name _ -> real (Own name)) own;
      functions =
        List.filter_map
          (function
            | Type _ -> None
            | Function { name; params } -> Some (name, List.map real params))
          items
        |> String.Map.of_list;
    }

  let new_struct name members = Struct { name; members }

  (* [found] has all that is [wanted], where a type with no definition can be
     any, and a struct has to be one with the same members. *)
  let match_ ~parameters ~found wanted =
    let found_type name = get name found.types in
    let struct_ name members =
      match found_type name with
      | Struct { members = other; _ } as found when members = other -> found
      | Struct _ | Int | Bool | Opaque _ -> raise Wrong
    in
    let wanted = view ~parameters ~opaque:found_type ~struct_ wanted in
    let is_in found name wanted =
      if get name found <> wanted then raise Wrong
    in
    String.Map.iter (is_in found.types) wanted.types;
    String.Map.iter (is_in found.functions) wanted.functions

  let none = String.Map.empty

  let add_parameter parameter { types; _ } parameters =
    String.Map.fold
      (fun name -> String.Map.add (in_parameter parameter name))
      types parameters

  (* What the body of a functor knows of its [parameters]. *)
  let inside { first; second } =
    let add parameter items parameters =
      let named = in_parameter parameter in
      let view =
        view ~parameters
          ~opaque:(fun name -> Opaque (named name))
          ~struct_:(fun name -> new_struct (named name))
          items
      in
      (view, add_parameter parameter view parameters)
    in
    let first, parameters = add First first none in
    match second with
    | None -> (first, None, parameters)
    | Some second ->
        let second, parameters = add Second second parameters in
        (first, Some second, parameters)

  (* The parameters of the interface are right as arguments. It gives what the
     types of the definition's are then. *)
  let match_parameters ~declared:(first, second) parameters =
    match_ ~parameters:none ~found:first parameters.first;
    let types = add_parameter First first none in
    match (second, parameters.second) with
    | None, None -> types
    | Some found, Some wanted ->
        match_ ~parameters:types ~found wanted;
        add_parameter Second found types
    | None, Some _ | Some _, None -> raise Wrong

  let types_of items =
    List.filter_map
      (function Type { name; _ } -> Some name | Function _ -> None)
      items

  (* [items] of the interface as the definition writes them. A type of a parameter
     there is what it is known to be, or whatever name the definition has for the
     same. [declared] are the types of the interface's parameters. *)
  let as_definition_writes ~declared { first; second } items =
    let names parameter items =
      types_of items |> List.map (fun name -> (parameter, name))
    in
    let names =
      names First first @ Option.fold ~none:[] ~some:(names Second) second
      |> List.map (fun (parameter, name) ->
          (get (in_parameter parameter name) declared, (parameter, name)))
    in
    let named real =
      let is_its_own (_, (parameter, name)) =
        match real with
        | Opaque own | Struct { name = own; _ } ->
            String.equal own (in_parameter parameter name)
        | Int | Bool -> false
      in
      let names = List.filter (fun (other, _) -> other = real) names in
      match (List.find_opt is_its_own names, names) with
      | Some (_, (parameter, name)), _ | None, (_, (parameter, name)) :: _ ->
          Of_parameter { parameter; name }
      | None, [] -> raise Wrong
    in
    let ty : ty -> ty = function
      | (Int | Bool | Own _) as ty -> ty
      | Of_parameter { parameter; name } -> (
          match get (in_parameter parameter name) declared with
          | Int -> Int
          | Bool -> Bool
          | (Opaque _ | Struct _) as real -> named real)
    in
    List.map
      (function
        | Type { name; definition } ->
            let definition =
              Option.map
                (function
                  | Alias of_ -> Alias (ty of_)
                  | Struct members -> Struct (List.map (map_member ty) members))
                definition
            in
            Type { name; definition }
        | Function { name; params } ->
            Function { name; params = List.map ty params })
      items

  let defined items =
    List.filter
      (function
        | Type { definition; _ } -> Option.is_some definition
        | Function _ -> false)
      items

  (* All that is in the body, with what it inherits and does not write. *)
  let whole_body { declared_parameters; parameters; declared; shown; body; _ } =
    let inherited =
      match shown with
      | Some { items; is_in_header = true } -> defined items
      | None when declared.is_in_header ->
          let _, _, types = inside declared_parameters in
          defined declared.items
          |> as_definition_writes ~declared:types parameters
      | Some { is_in_header = false; _ } | None -> []
    in
    let names = String.Set.of_list (types_of inherited) in
    let is_inherited = function
      | Type { name; _ } -> String.Set.mem name names
      | Function _ -> false
    in
    inherited @ List.filter (fun item -> not (is_inherited item)) body

  let use { types; functions } ~parameters use =
    let real : ty -> real = function
      | Int -> Int
      | Bool -> Bool
      | Own name -> get name types
      | Of_parameter { parameter; name } ->
          get (in_parameter parameter name) parameters
    in
    match use with
    | Converts { from; into } -> if real from <> real into then raise Wrong
    | Calls { function_; argument } ->
        if get function_ functions <> [ real argument ] then raise Wrong
    | Reads_member name -> (
        match get name types with
        | Struct _ -> ()
        | Int | Bool | Opaque _ -> raise Wrong)
    | Meets name -> ignore (get name types)

  (* The types of `ints` and `bools`, which the functors are applied to. *)
  let argument name ~key ~extra =
    String.Map.of_list
      [
        ("Key", key);
        ("Extra", extra);
        ( "Point",
          Struct { name = name ^ "::Point"; members = [ Pointer_to key ] } );
        ("inner::T", Bool);
      ]

  let ints = argument "ints" ~key:Int ~extra:Bool
  let bools = argument "bools" ~key:Bool ~extra:Int

  (** Whether the second argument has to have the `Key` of the first. *)
  let takes_ints_twice ({ second; _ } : parameters) =
    Option.value second ~default:[]
    |> List.exists (function
      | Type { name = "Key"; definition = Some (Alias (Of_parameter _)) } ->
          true
      | Type _ | Function _ -> false)

  let arguments declared_parameters =
    let argument types = { types; functions = none } in
    let second = if takes_ints_twice declared_parameters then ints else bools in
    add_parameter First (argument ints) none
    |> add_parameter Second (argument second)

  let is_right f = match f () with () -> true | exception Wrong -> false

  (* Whether the definition and what is under it are right. *)
  let definition
      ({ declared_parameters; parameters; declared; shown; uses_here; _ } as
       program) =
    is_right (fun () ->
        let first, second, _ = inside declared_parameters in
        let of_interface =
          match_parameters ~declared:(first, second) parameters
        in
        let body = whole_body program in
        let result ~parameters =
          let of_body =
            view ~parameters
              ~opaque:(fun _ -> raise Wrong)
              ~struct_:new_struct body
          in
          match shown with
          | None -> of_body
          | Some { items; _ } ->
              match_ ~parameters ~found:of_body items;
              let struct_ name _ = get name of_body.types in
              view ~parameters ~opaque:(fun name -> Opaque name) ~struct_ items
        in
        (* The body knows of `e::Key` only what `Q` says. *)
        let _, _, own = inside parameters in
        ignore (result ~parameters:own);
        (* A type that the definition does not ask for is only in [declared]. *)
        let _, _, types = inside declared_parameters in
        match_ ~parameters:types
          ~found:(result ~parameters:of_interface)
          declared.items;
        let arguments = arguments declared_parameters in
        List.iter
          (use (result ~parameters:arguments) ~parameters:arguments)
          uses_here)

  (* Whether the other file is, where `a` has only what the `.clmi` says. *)
  let elsewhere { declared_parameters; declared; uses_elsewhere; _ } =
    is_right (fun () ->
        let parameters = arguments declared_parameters in
        let a =
          view ~parameters
            ~opaque:(fun name -> Opaque name)
            ~struct_:new_struct declared.items
        in
        List.iter (use a ~parameters) uses_elsewhere)
end

module Random_program = struct
  let one_of random choices =
    List.nth choices (Random.State.int random (List.length choices))

  let happens random ~percent = Random.State.int random 100 < percent
  let first name : ty = Of_parameter { parameter = First; name }
  let second name : ty = Of_parameter { parameter = Second; name }

  (* `P` or `P2`, which the argument always has all of. [key] and [extra] are
     what is there. *)
  let declared_parameter random ~(key : ty) ~(extra : ty) =
    let type_ name definition =
      let definition =
        if happens random ~percent:25 then Some definition else None
      in
      Type { name; definition }
    in
    let at_times percent items =
      if happens random ~percent then items else []
    in
    [ type_ "Key" (Alias key) ]
    @ at_times 50
        [
          type_ "Extra" (Alias extra);
          Function { name = "hash"; params = [ Own "Extra" ] };
        ]
    @ at_times 35
        [
          Type
            {
              name = "Point";
              definition =
                (if happens random ~percent:60 then
                   Some (Struct [ Pointer_to (Own "Key") ])
                 else None);
            };
        ]
    @ at_times 35
        [
          type_ "inner::T" (Alias Bool);
          Function { name = "inner::size"; params = [ Own "inner::T" ] };
        ]
    @ [ Function { name = "compare"; params = [ Own "Key"; Own "Key" ] } ]

  let declared_parameters random =
    let first_parameter = declared_parameter random ~key:Int ~extra:Bool in
    let depends = happens random ~percent:50 in
    let second () =
      if depends then
        declared_parameter random ~key:Int ~extra:Bool
        |> List.map (function
          | Type { name = "Key"; definition = _ } ->
              Type { name = "Key"; definition = Some (Alias (first "Key")) }
          | (Type _ | Function _) as item -> item)
      else declared_parameter random ~key:Bool ~extra:Int
    in
    {
      first = first_parameter;
      second = (if happens random ~percent:35 then Some (second ()) else None);
    }

  let name_of = function Type { name; _ } | Function { name; _ } -> name

  (* Without what names a type which is not there. *)
  let well_formed items =
    let types = String.Set.of_list (Rules.types_of items) in
    let is_there : ty -> bool = function
      | Own name -> String.Set.mem name types
      | Int | Bool | Of_parameter _ -> true
    in
    List.filter
      (function
        | Type { definition = Some (Alias ty); _ } -> is_there ty
        | Type { definition = Some (Struct members); _ } ->
            List.for_all
              (function Pointer_to ty | Value_of ty -> is_there ty)
              members
        | Type { definition = None; _ } -> true
        | Function { params; _ } -> List.for_all is_there params)
      items

  (* [items] with some left out, and at times a change that is a mistake. *)
  let parameter random declared =
    let change = function
      | Type { name; definition } ->
          let definition =
            if happens random ~percent:40 then None
            else if happens random ~percent:6 then
              Some
                (one_of random
                   [
                     Alias (Int : ty);
                     Alias Bool;
                     Struct [ Pointer_to (Bool : ty) ];
                   ])
            else definition
          in
          Type { name; definition }
      | Function { name; params } ->
          let params =
            if happens random ~percent:2 then [ (Bool : ty) ] else params
          in
          Function { name; params }
    in
    let more =
      if happens random ~percent:3 then
        [ Function { name = "more"; params = [ Int ] } ]
      else []
    in
    List.filter
      (fun item ->
        happens random ~percent:(if name_of item = "Key" then 90 else 75))
      declared
    |> List.map change |> well_formed
    |> fun items -> items @ more

  (* Without what is of the first parameter and is not in there. *)
  let parameters random declared =
    let first_parameter = parameter random declared.first in
    let types = String.Set.of_list (Rules.types_of first_parameter) in
    let is_there = function
      | Type
          {
            definition = Some (Alias (Of_parameter { parameter = First; name }));
            _;
          } ->
          String.Set.mem name types
      | Type _ | Function _ -> true
    in
    let second =
      Option.map
        (fun items ->
          parameter random items |> List.filter is_there |> well_formed)
        declared.second
    in
    let second = if happens random ~percent:2 then None else second in
    { first = first_parameter; second }

  let types_of_parameters ({ first = items; second = others } : parameters) =
    List.map first (Rules.types_of items)
    @ List.map second (Rules.types_of (Option.value others ~default:[]))

  let names = [ "get"; "put"; "both" ]
  let types = [ "Key"; "Cell"; "Pair" ]

  let some_type random ~of_parameters types : ty =
    let own = List.map (fun name -> Own name) types in
    one_of random
      (own @ own
      @ (first "Key" :: of_parameters)
      @ if happens random ~percent:20 then [ (Int : ty) ] else [])

  (* The body has three types, and functions with one parameter. *)
  let body random ~of_parameters =
    let of_parameter () = one_of random (first "Key" :: of_parameters) in
    let member _ =
      if happens random ~percent:40 then Value_of (of_parameter ())
      else Pointer_to (of_parameter ())
    in
    let struct_ () = Struct (List.init (Random.State.int random 3) member) in
    let definition name =
      match name with
      | "Key" ->
          if happens random ~percent:70 then Alias (first "Key") else struct_ ()
      | "Pair" ->
          if happens random ~percent:75 then struct_ ()
          else Alias (of_parameter ())
      | _ ->
          if happens random ~percent:40 then struct_ ()
          else
            one_of random
              [ Alias (of_parameter ()); Alias Int; Alias (Own "Key") ]
    in
    List.map
      (fun name -> Type { name; definition = Some (definition name) })
      types
    @ List.filter_map
        (fun name ->
          if happens random ~percent:80 then
            Some
              (Function
                 { name; params = [ some_type random ~of_parameters types ] })
          else None)
        names

  (* A module type for [items], which shows a type or not, and is seldom wrong.
     One with a name is written outside the functor, where the parameter has no
     name, so a function there has `Key` for `e::Key`. *)
  let shown random items =
    let is_in_header = happens random ~percent:50 in
    let named : ty -> ty = function
      | Of_parameter { parameter = First; name = "Key" } when not is_in_header
        ->
          Own "Key"
      | (Int | Bool | Own _ | Of_parameter _) as ty -> ty
    in
    let can_be_written = function
      | Type _ -> true
      | Function { params; _ } ->
          is_in_header
          || List.for_all
               (function Of_parameter _ -> false | Int | Bool | Own _ -> true)
               params
    in
    let show = function
      | Type { name; definition } ->
          let definition =
            match definition with
            | Some (Alias (Int | Bool | Of_parameter _) as alias)
              when happens random ~percent:60 ->
                Some alias
            | Some (Struct _ as struct_)
              when is_in_header && happens random ~percent:60 ->
                Some struct_
            | Some (Alias _ | Struct _) | None ->
                if happens random ~percent:4 then Some (Alias (first "Key"))
                else None
          in
          Type { name; definition }
      | Function { name; params } ->
          let params =
            if happens random ~percent:4 then
              [ some_type random ~of_parameters:[] (Rules.types_of items) ]
            else params
          in
          let params = List.map named params in
          Function { name; params }
    in
    let items =
      List.filter (fun _ -> happens random ~percent:85) items
      |> List.map show |> List.filter can_be_written |> well_formed
    in
    { items; is_in_header }

  let use random ~of_parameters =
    let ty () = some_type random ~of_parameters types in
    match Random.State.int random 4 with
    | 0 | 1 -> Converts { from = ty (); into = ty () }
    | 2 -> Calls { function_ = one_of random names; argument = ty () }
    | _ -> Reads_member (one_of random types)

  let uses random ~of_parameters ~is_right =
    let uses = List.init 6 (fun _ -> use random ~of_parameters) in
    if happens random ~percent:75 then List.filter is_right uses
    else List.filteri (fun index _ -> index < 1) uses

  let make seed =
    let random = Random.State.make [| seed |] in
    let declared_parameters = declared_parameters random in
    let parameters = parameters random declared_parameters in
    let body =
      body random
        ~of_parameters:
          (types_of_parameters
             (if happens random ~percent:3 then declared_parameters
              else parameters))
    in
    (* The interface shows some of what is there, with its own types. *)
    let declared =
      match shown random body with
      | { items = []; _ } as declared ->
          {
            declared with
            items = [ Type { name = "Cell"; definition = None } ];
          }
      | declared -> declared
    in
    let shown =
      if happens random ~percent:35 then Some (shown random body) else None
    in
    let program =
      {
        declared_parameters;
        parameters;
        declared;
        shown;
        body;
        uses_here = [];
        uses_elsewhere = [];
      }
    in
    let uses =
      uses random ~of_parameters:(types_of_parameters declared_parameters)
    in
    let uses_here =
      uses ~is_right:(fun use ->
          Rules.definition { program with uses_here = [ use ] })
    in
    let uses_elsewhere =
      uses ~is_right:(fun use ->
          Rules.elsewhere { program with uses_elsewhere = [ use ] })
    in
    let meet =
      Rules.types_of declared.items
      |> List.filter (fun _ -> happens random ~percent:30)
      |> List.map (fun name -> Meets name)
    in
    { program with uses_here = uses_here @ meet; uses_elsewhere }
end

module Text = struct
  type t = {
    interface : string;  (** `coll.clmi` *)
    definition : string;  (** `coll.clm` *)
    user : string;  (** `user.clm` *)
    elsewhere : string;  (** `main.clm` *)
  }

  type names = { first : string; second : string }
  (** What the two parameters are called in a file. *)

  let in_interface = { first = "elem"; second = "other" }
  let in_definition = { first = "e"; second = "o" }

  let arguments parameters =
    {
      first = "ints";
      second = (if Rules.takes_ints_twice parameters then "ints" else "bools");
    }

  let ty ~own ~names : ty -> string = function
    | Int -> "int"
    | Bool -> "bool"
    | Of_parameter { parameter = First; name } -> names.first ^ "::" ^ name
    | Of_parameter { parameter = Second; name } -> names.second ^ "::" ^ name
    | Own name -> own ^ name

  let function_ ~ty name params =
    let param index param = Format.asprintf "%s* p%d" (ty param) index in
    Format.asprintf "int %s(%s)" name
      (String.concat ", " (List.mapi param params))

  let struct_ ~ty members =
    let member index = function
      | Pointer_to pointee -> Format.asprintf " %s* m%d;" (ty pointee) index
      | Value_of held -> Format.asprintf " %s m%d;" (ty held) index
    in
    Format.asprintf "struct { int count;%s }"
      (String.concat "" (List.mapi member members))

  let type_ ~ty name = function
    | Some (Alias definition) ->
        Format.asprintf "type %s = %s;" name (ty definition)
    | Some (Struct members) ->
        Format.asprintf "type %s = %s;" name (struct_ ~ty members)
    | None -> Format.asprintf "type %s;" name

  let lines ~indent items =
    List.map (fun item -> Format.asprintf "%s%s\n" indent item) items
    |> String.concat ""

  let without_prefix ~prefix text =
    if String.starts_with ~prefix text then
      let start = String.length prefix in
      Some (String.sub text start (String.length text - start))
    else None

  (* The items of [items] whose name is as `inner::T`, by the name in there. *)
  let in_inner items =
    let inner = without_prefix ~prefix:"inner::" in
    let ty : ty -> ty = function
      | Own name -> Own (Option.value (inner name) ~default:name)
      | (Int | Bool | Of_parameter _) as ty -> ty
    in
    List.filter_map
      (function
        | Type { name; definition } ->
            inner name |> Option.map (fun name -> Type { name; definition })
        | Function { name; params } ->
            inner name
            |> Option.map (fun name ->
                Function { name; params = List.map ty params }))
      items

  let is_in_inner item =
    String.starts_with ~prefix:"inner::" (Random_program.name_of item)

  (* What is between the braces of a module type. [is_written] is whether a
     definition is there, or given to it as in `R<Key = elem::Key>`. *)
  let members ~names ~is_written items =
    let ty = ty ~own:"" ~names in
    let item ~is_written = function
      | Type { name; definition } ->
          type_ ~ty name
            (match definition with
            | Some definition when is_written definition -> Some definition
            | Some _ | None -> None)
      | Function { name; params } -> function_ ~ty name params ^ ";"
    in
    let inner =
      match in_inner items with
      | [] -> []
      | inner ->
          let items = List.map (item ~is_written:(Fun.const true)) inner in
          [ Format.asprintf "module inner : { %s };" (String.concat " " items) ]
    in
    List.filter (fun item -> not (is_in_inner item)) items
    |> List.map (item ~is_written)
    |> fun items -> lines ~indent:"    " (items @ inner)

  let is_given = function Alias _ -> true | Struct _ -> false

  let module_type name items =
    Format.asprintf "module type %s {\n%s}\n" name
      (members ~names:in_definition
         ~is_written:(fun definition -> not (is_given definition))
         items)

  let with_given ~names name items =
    let given = function
      | Type { name; definition = Some (Alias definition) } as item
        when not (is_in_inner item) ->
          Some (Format.asprintf "%s = %s" name (ty ~own:"" ~names definition))
      | Type _ | Function _ -> None
    in
    match List.filter_map given items with
    | [] -> name
    | given -> Format.asprintf "%s<%s>" name (String.concat ", " given)

  (* The declaration of [name] above the functor, and what the header has. *)
  let result ~names name { items; is_in_header } =
    if is_in_header then
      ( "",
        Format.asprintf "{\n%s}"
          (members ~names ~is_written:(Fun.const true) items) )
    else (module_type name items, with_given ~names name items)

  let parameters ~names name ({ first; second } : parameters) =
    let declaration = module_type name first in
    let first =
      Format.asprintf "%s : %s" names.first (with_given ~names name first)
    in
    match second with
    | None -> (declaration, first)
    | Some second ->
        let other = name ^ "2" in
        ( declaration ^ module_type other second,
          Format.asprintf "%s, %s : %s" first names.second
            (with_given ~names other second) )

  (* Without the types that the module type in the header, or in the `.clmi`,
     defines for it. *)
  let body { declared; shown; body; _ } =
    let ty = ty ~own:"" ~names:in_definition in
    let { items; is_in_header } = Option.value shown ~default:declared in
    let inherited =
      if is_in_header then
        Rules.types_of (Rules.defined items) |> String.Set.of_list
      else String.Set.empty
    in
    let item = function
      | Type { name; _ } when String.Set.mem name inherited -> None
      | Type { name; definition } -> Some (type_ ~ty name definition)
      | Function { name; params } ->
          Some (function_ ~ty name params ^ " { return 0; }")
    in
    lines ~indent:"    " (List.filter_map item body)

  let uses ~names ~of_ uses =
    let ty = ty ~own:(of_ ^ "::") ~names in
    let use index = function
      | Converts { from; into } ->
          Format.asprintf "%s* f%d(%s* x) { return x; }" (ty into) index
            (ty from)
      | Calls { function_; argument } ->
          Format.asprintf "int f%d(%s* x) { return %s::%s(x); }" index
            (ty argument) of_ function_
      | Reads_member name ->
          Format.asprintf "int f%d(%s* x) { return x.count; }" index
            (ty (Own name))
      | Meets name ->
          Format.asprintf "%s* f%d(user::a::%s* x) { return x; }"
            (ty (Own name)) index name
    in
    lines ~indent:"" (List.mapi use uses)

  let application functor_ ~names ({ second; _ } : parameters) =
    match second with
    | None -> Format.asprintf "%s(%s)" functor_ names.first
    | Some _ -> Format.asprintf "%s(%s, %s)" functor_ names.first names.second

  let includes =
    {|module ints = #include "ints";
module bools = #include "bools";
|}

  let of_program
      ({
         declared_parameters;
         parameters = own;
         declared;
         shown;
         uses_here;
         uses_elsewhere;
         _;
       } as program) =
    let arguments = arguments declared_parameters in
    let interface =
      let types, parameters =
        parameters ~names:in_interface "P" declared_parameters
      in
      let type_, result = result ~names:in_interface "R" declared in
      Format.asprintf "%s%smodule f(%s) : %s;\n" types type_ parameters result
    in
    let definition =
      let types, parameters = parameters ~names:in_definition "Q" own in
      let type_, ascription =
        match shown with
        | None -> ("", "")
        | Some shown ->
            let type_, shown = result ~names:in_definition "W" shown in
            (type_, " : " ^ shown)
      in
      Format.asprintf
        {|%smodule user = #include "user";
%s%smodule f(%s)%s {
%s}
module mine = %s;
%s|}
        includes types type_ parameters ascription (body program)
        (application "f" ~names:arguments own)
        (uses ~names:arguments ~of_:"mine" uses_here)
    in
    let user =
      Format.asprintf {|%smodule coll = #include "coll";
module a = %s;
|}
        includes
        (application "coll::f" ~names:arguments declared_parameters)
    in
    let elsewhere = user ^ uses ~names:arguments ~of_:"a" uses_elsewhere in
    { interface; definition; user; elsewhere }
end

let argument ~key ~extra =
  Format.asprintf
    {|module inner = #include "inner";
type Key = %s;
type Extra = %s;
type Point = struct { int count; Key* m0; };
int compare(Key* a, Key* b) { return 0; }
int hash(Extra* a) { return 0; }
|}
    key extra

let inner = {|type T = bool;
int size(T* a) { return 0; }
|}

(** What the compiler says, or what the rules do. *)
type verdict = Right | Wrong of { messages : string list }

let agrees a b =
  match (a, b) with
  | Right, Right | Wrong _, Wrong _ -> true
  | Right, Wrong _ | Wrong _, Right -> false

let of_rules is_right = if is_right then Right else Wrong { messages = [] }

let pp_verdict ppf = function
  | Right -> Format.pp_print_string ppf "right"
  | Wrong { messages } ->
      Format.fprintf ppf "wrong %s" (String.concat ", " messages)

(* Goes as far as the code that `Mono` makes, and checks it. *)
let compile directory file =
  let options : Driver.options =
    {
      project_root = directory;
      include_paths = [];
      defines = [];
      verify = true;
      line_directives = false;
    }
  in
  match Driver.lower options Path.(directory / file) with
  | Error failure -> failwith failure
  | Ok { output = Some _; _ } -> Right
  | Ok { sources; output = None } ->
      let messages =
        List.concat_map
          (fun ({ diagnostics; _ } : Driver.source) -> diagnostics)
          sources
        |> List.filter Source.Diagnostic.is_error
        |> List.map (fun ({ message; _ } : Source.Diagnostic.t) -> message)
      in
      Wrong { messages }

type counts = { right : int; wrong_definition : int; wrong_use : int }

(* A mistake in `coll.clm` is one of `main.clm` too, as that needs the code of
   the functor, so `main.clm` is only compiled if there is none. *)
let check directory counts seed =
  let program = Random_program.make seed in
  let { Text.interface; definition; elsewhere; user } =
    Text.of_program program
  in
  let expect file rules =
    let expected = of_rules rules in
    let found =
      match compile directory file with
      | verdict -> Ok verdict
      | exception e -> Error (Printexc.to_string e)
    in
    match found with
    | Ok found when agrees expected found -> ()
    | Ok _ | Error _ ->
        Format.printf
          {|program %d: %s should be %a, and is %a
--- coll.clmi
%s--- coll.clm
%s--- main.clm
%s@.|}
          seed file pp_verdict expected
          (Format.pp_print_result ~ok:pp_verdict ~error:Format.pp_print_string)
          found interface definition elsewhere
  in
  Fs.write Path.(directory / "coll.clmi") interface;
  Fs.write Path.(directory / "coll.clm") definition;
  Fs.write Path.(directory / "main.clm") elsewhere;
  Fs.write Path.(directory / "user.clm") user;
  let definition_is_right = Rules.definition program in
  expect "coll.clm" definition_is_right;
  if not definition_is_right then
    { counts with wrong_definition = counts.wrong_definition + 1 }
  else
    let main_is_right = Rules.elsewhere program in
    expect "main.clm" main_is_right;
    if main_is_right then { counts with right = counts.right + 1 }
    else { counts with wrong_use = counts.wrong_use + 1 }

let%expect_test "the definition of a declared functor is right by the rules" =
  let directory =
    Fs.canonicalize (Path.of_string (Filename.temp_dir "clam" ""))
  in
  let write name text = Fs.write Path.(directory / name) text in
  write "ints.clm" (argument ~key:"int" ~extra:"bool");
  write "bools.clm" (argument ~key:"bool" ~extra:"int");
  write "inner.clm" inner;
  let { right; wrong_definition; wrong_use } =
    List.init 800 Fun.id
    |> List.fold
         ~init:{ right = 0; wrong_definition = 0; wrong_use = 0 }
         (check directory)
  in
  [
    "ints.clm";
    "bools.clm";
    "inner.clm";
    "user.clm";
    "coll.clmi";
    "coll.clm";
    "main.clm";
  ]
  |> List.iter (fun name -> Fs.remove Path.(directory / name));
  Sys.rmdir (Path.to_string directory);
  Format.printf "%d right, %d wrong definitions, %d wrong uses@." right
    wrong_definition wrong_use;
  [%expect {| 289 right, 441 wrong definitions, 70 wrong uses |}]
