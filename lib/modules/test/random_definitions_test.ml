(* Files whose `.clmi` declares modules, which the `.clm` defines from each other
   and in any order:

     lib.clmi    module t : Shape;
                 module s : { module inner = t; };
     lib.clm     module s = users;
                 module w1 = s;
                 module t = w1::inner;

   Some have a functor with such modules in its module type, which the `.clm` has
   in full or the `.clmi` declares:

     lib.clmi    module g(e : Shape) : { module t : Shape; };
     lib.clm     module g(e : Shape) { module t = one; }

   Most are wrong, and in ways that nobody would think of. Which definitions are
   wrong can take several readings of the file, and this looks for a program where
   the readings do not come to an end, or where something else raises. The programs
   are the same in each run. *)

type program = { clmi : string; clm : string }

let parse src =
  let { Lexer.tokens; diagnostics; comments = _ } = Lexer.run src in
  let tree, parse_diagnostics = Parser.parse_file tokens in
  match (diagnostics @ parse_diagnostics, Ast.file (Cst.Node.root tree)) with
  | [], Some file -> file
  | _ :: _, _ | [], None -> failwith "a program that does not parse"

type read_so_far = { ids : Symbol.Module_id.Set.t; loaded : Modules.Loaded.t }

let module_id name =
  let file = Path.of_string (Format.asprintf "/%s" name) in
  Symbol.Module_id.of_file ~project_root:(Path.of_string "/") file

(* The module [m], which is read once however often it is included, as the driver
   does it. *)
let included read_so_far m : _ Modules.included =
  let module_id = Modules.id m in
  let { ids; loaded } = !read_so_far in
  if not (Symbol.Module_id.Set.mem module_id ids) then
    read_so_far :=
      {
        ids = Symbol.Module_id.Set.add module_id ids;
        loaded = Modules.Loaded.add m loaded;
      };
  Included (Modules.File_module { module_id; loaded = !read_so_far.loaded })

(* The modules that the programs include. Two of them have a mistake of their own:
   one is missing, and one has a module in it that is not known. *)
let rec include_ read_so_far ~interface = function
  | Modules.Headers _ | Module (In_include_paths _) -> Modules.Not_found
  | Module (Beside name) -> (
      let read src =
        let ({ module_; _ } : Modules.read) =
          Modules.of_implementation (module_id name) ~interface:None
            ~loaded:!read_so_far.loaded
            ~include_:(include_ read_so_far ~interface)
            (parse src)
        in
        included read_so_far module_
      in
      match name with
      | "one" | "two" -> read "type T = int; T* make() { return nullptr; }"
      | "users" -> read {|module inner = #include "one";|}
      | "users2" -> read {|module inner = #include "two";|}
      | "pack" ->
          read {|module has = #include "users";
module same = #include "one";|}
      | "pack2" ->
          read {|module has = #include "users2";
module same = #include "two";|}
      | "bad" -> read "module inner = no_such_module;"
      | "a" -> (
          match interface with
          | Some interface -> included read_so_far interface
          | None -> Not_found)
      | _ -> Not_found)

(* What is reported for [program]. *)
let errors { clmi; clm } =
  let lib = module_id "lib" in
  let read_so_far =
    ref { ids = Symbol.Module_id.Set.empty; loaded = Modules.Loaded.empty }
  in
  let ({ module_ = interface; diagnostics = in_interface; _ } : Modules.read) =
    Modules.of_interface lib ~loaded:!read_so_far.loaded
      ~include_:(include_ read_so_far ~interface:None)
      (parse clmi)
  in
  let ({ diagnostics = in_implementation; _ } : Modules.read) =
    Modules.of_implementation lib ~interface:(Some interface)
      ~loaded:!read_so_far.loaded
      ~include_:(include_ read_so_far ~interface:(Some interface))
      (parse clm)
  in
  in_interface @ in_implementation

let is_right program = List.is_empty (errors program)

let print_program { clmi; clm } what =
  Format.printf {|%s
--- lib.clmi
%s--- lib.clm
%s
|} what clmi clm

(* A random program has a few choices at each step. *)
let one_of random choices =
  (List.nth [@alert "-slow_search"]) choices
    (Random.State.int random ((List.length [@alert "-slow_search"]) choices))

let happens random ~percent = Random.State.int random 100 < percent

let shuffled random items =
  List.map (fun item -> (Random.State.bits random, item)) items
  |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
  |> List.map (fun (_, item) -> item)

(* `Shape`, or `{ module inner = t; }` for the `t` of the interface. *)
type kind = Shape | Holder

(* What a definition can name: mostly what is defined above it, or what `a` gives,
   which includes the interface. Some programs have [mistakes] of other kinds
   too. *)
let definition random ~mistakes ~above kind =
  let of_kind wanted =
    List.filter_map
      (fun (name, kind) -> if kind = wanted then Some name else None)
      above
  in
  let shapes =
    ("one" :: of_kind Shape)
    @ List.map (Format.asprintf "%s::inner") (of_kind Holder)
  in
  let choices =
    match kind with
    | Shape ->
        (if mistakes then [ "two" ] else [])
        @ [ "a::t"; "a::u" ] @ shapes @ shapes
    | Holder ->
        (if mistakes then [ {|#include "missing"|}; "bad"; "a::s" ] else [])
        @ [ "users"; Format.asprintf "wrap(%s)" (one_of random shapes) ]
        @ of_kind Holder @ of_kind Holder
  in
  one_of random choices

let definitions random ~mistakes ~above names =
  let define (above, lines) (name, kind) =
    let line =
      Format.asprintf "module %s = %s;" name
        (definition random ~mistakes ~above kind)
    in
    ((name, kind) :: above, line :: lines)
  in
  let _, lines = List.fold ~init:(above, []) define (shuffled random names) in
  String.concat "\n" (List.rev lines)

let program seed =
  let random = Random.State.make [| seed |] in
  let mistakes = happens random ~percent:30 in
  let holder name =
    Format.asprintf "module %s : { module inner = %s; };" name
      (one_of random [ "t"; "u" ])
  in
  let holders = [ "s"; "r"; "q" ] in
  let file =
    definitions random ~mistakes ~above:[]
      ([ ("t", Shape); ("u", Shape); ("w1", Holder); ("w2", Shape) ]
      @ List.map (fun name -> (name, Holder)) holders)
  in
  let functor_in_interface, functor_ =
    if happens random ~percent:40 then
      let ascription =
        {|: {
    module t : Shape;
    module s : { module inner = t; };
    module r : { module inner = t; };
}|}
      in
      let functor_ ascription =
        Format.asprintf {|module g(e : Shape) %s {
%s
}
|} ascription
          (definitions random ~mistakes ~above:[]
             [ ("t", Shape); ("s", Holder); ("r", Holder) ])
      in
      if happens random ~percent:50 then
        (Format.asprintf "module g(e : Shape) %s;" ascription, functor_ "")
      else ("", functor_ ascription)
    else ("", "")
  in
  let clmi =
    Format.asprintf
      {|module type Shape { type T; T* make(); }
module t : Shape;
module u : Shape;
%s
%s
|}
      (String.concat "\n" (List.map holder holders))
      functor_in_interface
  in
  let clm =
    Format.asprintf
      {|module one = #include "one";
module two = #include "two";
module users = #include "users";
%smodule a = #include "a";
module wrap(elem : Shape) { module inner = elem; }
%s
%s|}
      (if mistakes then {|module bad = #include "bad";
|} else "")
      file functor_
  in
  { clmi; clm }

let%expect_test "each program is right or wrong, and none raises" =
  let count (right, wrong) seed =
    let program = program seed in
    match is_right program with
    | true -> (right + 1, wrong)
    | false -> (right, wrong + 1)
    | exception e ->
        print_program program (Printexc.to_string e);
        (right, wrong)
  in
  let right, wrong = List.fold ~init:(0, 0) count (List.init 2000 Fun.id) in
  Format.printf "%d right, %d wrong@." right wrong;
  [%expect {| 327 right, 1673 wrong |}]

(* The definitions that are reported, looked at by rules of their own. The
   interface is the same for all:

     module s : { module inner = t; };      as r, and q with u *)
module Judged = struct
  type shape = One | Two | Shape of string | Inner of holder

  and holder =
    | Users
    | Users2
    | Wrap of shape
        (** `wrap(t)`, whose `inner` is a module of its own in each definition
        *)
    | Holder of string

  type definition = Shape_as of shape | Holder_as of holder
  type t = (string * definition) list

  let declared = [ ("s", "t"); ("r", "t"); ("q", "u") ]

  let interface =
    {|module type Shape { type T; T* make(); }
module t : Shape;
module u : Shape;
module s : { module inner = t; };
module r : { module inner = t; };
module q : { module inner = u; };
|}

  (* Each name is defined below what it names. *)
  let make seed : t =
    let random = Random.State.make [| seed |] in
    let define defined (name, is_shape) =
      let of_kind shape =
        List.filter_map
          (fun (name, definition) ->
            match definition with
            | Shape_as _ when shape -> Some name
            | Holder_as _ when not shape -> Some name
            | Shape_as _ | Holder_as _ -> None)
          defined
      in
      let holders =
        [ Users; Users; Users2 ]
        @ List.concat_map
            (fun name -> [ Holder name; Holder name ])
            (of_kind false)
      in
      let shapes =
        [ One; One; Two ]
        @ List.map (fun name -> Shape name) (of_kind true)
        @ List.map (fun holder -> Inner holder) holders
      in
      let definition =
        if is_shape then Shape_as (one_of random shapes)
        else if happens random ~percent:20 then
          Holder_as (Wrap (one_of random shapes))
        else Holder_as (one_of random holders)
      in
      (name, definition) :: defined
    in
    [ ("t", true); ("u", true); ("s", false); ("r", false); ("q", false) ]
    @ [ ("w1", false); ("w2", false); ("local", true) ]
    |> shuffled random |> List.fold ~init:[] define |> List.rev

  let rec shape_text = function
    | One -> "one"
    | Two -> "two"
    | Shape name -> name
    | Inner holder -> holder_text holder ^ "::inner"

  and holder_text = function
    | Users -> "users"
    | Users2 -> "users2"
    | Wrap shape -> Format.asprintf "wrap(%s)" (shape_text shape)
    | Holder name -> name

  let head =
    {|module one = #include "one";
module two = #include "two";
module users = #include "users";
module users2 = #include "users2";
module wrap(elem : Shape) { module inner = elem; }
|}

  let line (name, definition) =
    let text =
      match definition with
      | Shape_as shape -> shape_text shape
      | Holder_as holder -> holder_text holder
    in
    Format.asprintf "module %s = %s;\n" name text

  let text definitions =
    {
      clmi = interface;
      clm = head ^ String.concat "" (List.map line definitions);
    }

  (* The names whose definitions are reported, or [None] if something else is. *)
  let reported definitions =
    let ({ clm; _ } as program) = text definitions in
    let lines = Source.Lines.of_text clm in
    let line_of offset = (Source.Lines.position lines offset).line in
    let first_line = line_of (Source.Offset.of_int (String.length head)) in
    let names = Array.of_list (List.map (fun (name, _) -> name) definitions) in
    let name_at offset =
      let index = line_of offset - first_line in
      if index < Array.length names then Some names.(index) else None
    in
    errors program
    |> List.map (fun ({ location; _ } : Source.Diagnostic.t) ->
        match location with At { start; _ } -> name_at start | In_file -> None)

  exception Circle

  type real = Real_one | Real_two | Made_in of string

  (* What the `inner` of the definition [name] is, and what the interface wants
     it to be. The definitions in [wrong] are what the interface declares. *)
  let inner_and_wanted definitions ~wrong name =
    let definitions = String.Map.of_list definitions in
    let once seen name =
      if String.Set.mem name seen then raise Circle
      else String.Set.add name seen
    in
    let rec shape ~seen = function
      | One -> Real_one
      | Two -> Real_two
      | Shape name -> shape_named ~seen name
      | Inner Users -> Real_one
      | Inner Users2 -> Real_two
      | Inner (Wrap _) -> failwith "an application in a path"
      | Inner (Holder name) -> inner_named ~seen name
    and shape_named ~seen name =
      match String.Map.find name definitions with
      | Shape_as definition -> shape ~seen:(once seen name) definition
      | Holder_as _ -> failwith "a holder in the place of a shape"
    and inner_named ~seen name =
      let seen = once seen name in
      match String.Map.find_opt name (String.Map.of_list declared) with
      | Some wanted when String.Set.mem name wrong -> shape_named ~seen wanted
      | Some _ | None -> inner_of ~seen name
    and inner_of ~seen name =
      match String.Map.find name definitions with
      | Holder_as (Wrap _) -> Made_in name
      | Holder_as holder -> shape ~seen (Inner holder)
      | Shape_as _ -> failwith "a shape in the place of a holder"
    in
    let wanted = String.Map.find name (String.Map.of_list declared) in
    ( inner_of ~seen:(String.Set.singleton name) name,
      shape_named ~seen:String.Set.empty wanted )

  let is_wrong definitions ~wrong name =
    match inner_and_wanted definitions ~wrong name with
    | inner, wanted -> inner <> wanted
    | exception Circle -> true

  type verdict = Agrees | Agrees_as_first | Differs of string

  let judge definitions =
    let declared = List.map (fun (name, _) -> name) declared in
    match reported definitions with
    | [] ->
        let is_wrong = is_wrong definitions ~wrong:String.Set.empty in
        if List.exists is_wrong declared then
          Differs "nothing is reported, and it is wrong"
        else Agrees
    | names when List.exists Option.is_none names ->
        Differs "something else is reported"
    | names -> (
        let names = List.filter_map Fun.id names in
        let wrong = String.Set.of_list names in
        let first =
          List.find_map
            (fun (name, _) ->
              if String.Set.mem name wrong then Some name else None)
            definitions
        in
        match
          List.filter
            (fun name -> not (is_wrong definitions ~wrong name))
            (String.Set.elements wrong)
        with
        | [] -> Agrees
        | [ name ] when Option.equal String.equal (Some name) first ->
            Agrees_as_first
        | names ->
            Differs
              (Format.asprintf "`%s` is right with the others as declared"
                 (String.concat "`, `" names)))
end

(* A definition that is reported has to be wrong when the others that are
   reported are what the interface declares. But what a reading confirms as wrong
   is never looked at again, so it can turn out to be right:

   - The first that a reading finds wrong again is confirmed without another look
     ([look_at_found_again]), as that is what makes the readings end.
   - Any other can be wrong in that look, and right once a later reading has found
     one more that is wrong.

   Here it is always the first one in the file. In 13 of the first 20000 programs
   it is another one. *)
let%expect_test "each definition that is reported is wrong" =
  let count (agree, first) seed =
    let definitions = Judged.make seed in
    match Judged.judge definitions with
    | Agrees -> (agree + 1, first)
    | Agrees_as_first -> (agree, first + 1)
    | Differs why ->
        print_program (Judged.text definitions) why;
        (agree, first)
  in
  let agree, first = List.fold ~init:(0, 0) count (List.init 300 Fun.id) in
  Format.printf "%d agree, %d only as the first@." agree first;
  [%expect {| 298 agree, 2 only as the first |}]

(* Files that name their modules through `a`, a file that includes the interface,
   so that a definition can lead back to itself, or to one below it:

     lib.clmi    module s : { module inner = t; };
                 module p : { module inner = s::inner; };
     lib.clm     module a = #include "a";
                 module s = a::p;
                 module p = users; *)
let program_through_another seed =
  let random = Random.State.make [| seed |] in
  let one_of choices = one_of random choices in
  let through name = one_of [ name; name; "a::" ^ name ] in
  (* More of the files with only one shape in them are right. *)
  let one_shape = happens random ~percent:50 in
  let of_two one two = if one_shape then one else one_of [ one; two ] in
  let holders = [ "s"; "r"; "q"; "p" ] in
  let inner_of name = through name ^ "::inner" in
  let shape () =
    match Random.State.int random 10 with
    | 0 | 1 | 2 -> of_two "one" "two"
    | 3 | 4 -> through (one_of [ "t"; "u"; "v" ])
    | 5 | 6 -> inner_of (one_of holders)
    | 7 -> "a::again::inner"
    | 8 -> "deep::has::inner"
    | _ -> "deep::same"
  in
  let holder () =
    match Random.State.int random 10 with
    | 0 | 1 -> of_two "users" "users2"
    | 2 | 3 | 4 -> through (one_of holders)
    | 5 -> "deep::has"
    | 6 | 7 -> one_of [ "a::again"; "w1" ]
    | _ when one_shape -> "users"
    | _ -> Format.asprintf "wrap(%s)" (shape ())
  in
  let definition name text = Format.asprintf "module %s = %s;\n" name text in
  let functor_ index =
    Format.asprintf
      {|module g%d(e : Shape, h : Has) : {
    module t : Shape;
    module s : { module inner = t; };
} {
    %s    %s}
|}
      index
      (definition "s" (one_of [ "users"; "users2"; "h"; holder () ]))
      (definition "t" (one_of [ "one"; "e"; "h::inner"; shape () ]))
  in
  let definitions =
    List.map (fun name -> definition name (shape ())) [ "t"; "u"; "v" ]
    @ List.map (fun name -> definition name (holder ())) ("w1" :: holders)
    @ List.filter_map
        (fun index ->
          if happens random ~percent:20 then Some (functor_ index) else None)
        [ 0; 1; 2 ]
    |> shuffled random |> String.concat ""
  in
  let deep =
    definition "deep"
      (if happens random ~percent:20 then "a::deep" else of_two "pack" "pack2")
  in
  {
    clmi =
      {|module type Shape { type T; T* make(); }
module type Has { module inner : Shape; }
module t : Shape;
module u : Shape;
module v : Shape;
module s : { module inner = t; };
module r : { module inner = u; };
module q : Has;
module p : { module inner = s::inner; };
module again = s;
module deep : { module has : Has; module same = t; };
|};
    clm =
      ({|module one = #include "one";
module two = #include "two";
module users = #include "users";
module users2 = #include "users2";
module pack = #include "pack";
module pack2 = #include "pack2";
module a = #include "a";
module wrap(elem : Shape) { module inner = elem; }
|}
      ^
      if happens random ~percent:80 then deep ^ definitions
      else definitions ^ deep);
  }

let%expect_test "a file that includes its own interface ends too" =
  let count (right, wrong) seed =
    let program = program_through_another seed in
    match is_right program with
    | true -> (right + 1, wrong)
    | false -> (right, wrong + 1)
    | exception e ->
        print_program program (Printexc.to_string e);
        (right, wrong)
  in
  let right, wrong = List.fold ~init:(0, 0) count (List.init 300 Fun.id) in
  Format.printf "%d right, %d wrong@." right wrong;
  [%expect {| 9 right, 291 wrong |}]
