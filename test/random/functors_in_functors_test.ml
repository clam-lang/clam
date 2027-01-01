(* Programs of functors that are written in others, to any depth:

     // lib.clm                              // main.clm
     module f1(e : Any) {                    module lib = #include "lib";
         int n2 = 0;                         module m6 = lib::f1(x);
         module f3(e4 : Any) {               module m7 = m6::f3(y);
             int n5 = 0;                     int main() { m7::go(); return 0; }
             void go() { n5 = 1 + n2; e::num(); }
         }
     }

   [meaning_of] says what each name in such a program has to be, without the
   compiler: `m7::go` reads the `n2` of `m6` and calls the `num` of `x`. This
   follows from what a functor is in OCaml:

   - Each application has variables and functions of its own. So one of these is
     known by its name and by the modules that lead to it: `n2` in [lib; ...].
   - A struct is known by its functor and the arguments, also those of the
     functors around it. So two paths can lead to one struct.

   A module type can hide what is in a module, and so can a `lib.clmi`, which some
   programs have. That changes what a path can name, and not what `go` does.

   Then the compiler makes Core of the program. [compare_core] goes through it
   from `main` on, and each function has to use what [meaning_of] says. Each name also
   has to say in which module it is, as the names in the C are made of that. The
   programs are the same in each run. *)

module Names = Map.Make (String)

(** {1 Programs} *)

type path = string list

type use =
  | Assign of { into : path; reads : path list }  (** `m1::n2 = 1 + n3 + n4;` *)
  | Run of path  (** `m1::go();` *)
  | Use_argument of string  (** `e::num();` *)

type item =
  | Variable of string
  | Struct of { name : string; key_of : string; next : path option }
      (** [type t1 = struct { e::Key key; m1::t2*? next; };] *)
  | Functor of {
      name : string;
      parameter : string;
      hides : bool;  (** `: Runs`, so that only `go` is seen *)
      body : body;
    }
  | Application of {
      name : string;
      hides : bool;
      functor_ : path;
      argument : string;
    }
  | Alias of { name : string; path : path }  (** of a module or a functor *)

and body = { items : item list; uses : use list  (** what `go` does *) }

let path_text = String.concat "::"

let use_text = function
  | Assign { into; reads } ->
      Format.asprintf "%s = %s;" (path_text into)
        (String.concat " + " ("1" :: List.map path_text reads))
  | Run path -> path_text path ^ "::go();"
  | Use_argument name -> name ^ "::num();"

let indented = List.map (fun line -> "    " ^ line)
let ascription hides = if hides then " : Runs" else ""

let rec item_lines = function
  | Variable name -> [ Format.asprintf "int %s = 0;" name ]
  | Struct { name; key_of; next } ->
      let next =
        Option.map (fun path -> path_text path ^ "*? next; ") next
        |> Option.value ~default:""
      in
      [
        Format.asprintf "type %s = struct { %s::Key key; %s};" name key_of next;
      ]
  | Functor { name; parameter; hides; body } ->
      [
        Format.asprintf "module %s(%s : Any)%s {" name parameter
          (ascription hides);
      ]
      @ indented (body_lines body)
      @ [ "}" ]
  | Application { name; hides; functor_; argument } ->
      [
        Format.asprintf "module %s%s = %s(%s);" name (ascription hides)
          (path_text functor_) argument;
      ]
  | Alias { name; path } ->
      [ Format.asprintf "module %s = %s;" name (path_text path) ]

and body_lines { items; uses } =
  List.concat_map item_lines items
  @ [ "void go() {" ]
  @ indented (List.map use_text uses)
  @ [ "}" ]

let lines lines = String.concat "" (List.map (fun line -> line ^ "\n") lines)

(** {1 What the names of a program have to be} *)

(* Where a struct is written: in a file, or in what a functor makes. *)
type place =
  | File of string
  | Applied of { functor_in : place; name : string; argument : string }

type function_or_variable = {
  modules : string list;  (** that lead to it, from the file on *)
  name : string;
}

type value =
  | Variable_of of function_or_variable
  | Struct_in of { place : place; name : string }
  | Module of module_
  | Functor_in of {
      place : place;
      name : string;
      parameter : string;
      hides : bool;
      body : body;
      sees : value Names.t;
    }
  | Argument of string  (** the file `x` or `y` *)

and module_ = {
  modules : string list;
  members : value Names.t;
  goes : used list Lazy.t;  (** what its `go` uses, in order *)
}

and used = Used of function_or_variable | Goes of module_

let rec find names = function
  | [] -> failwith "an empty path"
  | [ name ] -> Names.find name names
  | name :: rest -> (
      match Names.find name names with
      | Module { members; _ } -> find members rest
      | Variable_of _ | Struct_in _ | Functor_in _ | Argument _ ->
          failwith "a path through what is no module")

let argument_at names name =
  match Names.find name names with
  | Argument file -> file
  | Variable_of _ | Struct_in _ | Functor_in _ | Module _ ->
      failwith "an argument that is no file"

let variable_at names path =
  match find names path with
  | Variable_of variable -> Used variable
  | Struct_in _ | Functor_in _ | Module _ | Argument _ ->
      failwith "a use of what is no variable"

let used_in names = function
  | Assign { into; reads } -> List.map (variable_at names) (reads @ [ into ])
  | Run path -> (
      match find names path with
      | Module module_ -> [ Goes module_ ]
      | Variable_of _ | Struct_in _ | Functor_in _ | Argument _ ->
          failwith "a `go` of what is no module")
  | Use_argument name ->
      [ Used { modules = [ argument_at names name ]; name = "num" } ]

let shown ~hides module_ =
  if hides then { module_ with members = Names.empty } else module_

(* The module that [body] is, where [sees] is what is around it. *)
let rec module_of ~place ~modules ~sees { items; uses } =
  let add (sees, members) item =
    let name, value =
      match item with
      | Variable name -> (name, Variable_of { modules; name })
      | Struct { name; _ } -> (name, Struct_in { place; name })
      | Functor { name; parameter; hides; body } ->
          (name, Functor_in { place; name; parameter; hides; body; sees })
      | Alias { name; path } -> (name, find sees path)
      | Application { name; hides; functor_; argument } ->
          let module_ =
            apply (find sees functor_)
              ~argument:(argument_at sees argument)
              ~modules:(modules @ [ name ])
          in
          (name, Module (shown ~hides module_))
    in
    (Names.add name value sees, Names.add name value members)
  in
  let sees, members = List.fold ~init:(sees, Names.empty) add items in
  { modules; members; goes = lazy (List.concat_map (used_in sees) uses) }

and apply functor_ ~argument ~modules =
  match functor_ with
  | Functor_in { place; name; parameter; hides; body; sees } ->
      module_of body ~modules
        ~place:(Applied { functor_in = place; name; argument })
        ~sees:(Names.add parameter (Argument argument) sees)
      |> shown ~hides
  | Variable_of _ | Struct_in _ | Module _ | Argument _ ->
      failwith "an application of what is no functor"

type declaration = { declared : string; line : string }

(* How the `.clmi` of a file declares [item], if it does. Every module and every
   functor is shown by the module type `Runs`. The `.clm` sees all that the
   definition of a functor shows, also in its applications. *)
let in_interface = function
  | Functor { name; parameter; _ } ->
      let line = Format.asprintf "module %s(%s : Any) : Runs;" name parameter in
      Some { declared = name; line }
  | Application { name; _ } ->
      Some { declared = name; line = Format.asprintf "module %s : Runs;" name }
  | Variable _ | Struct _ | Alias _ -> None

(* The module [module_] of a file with [items], as others see it by its
   `.clmi`. *)
let behind_interface items module_ =
  let show members { declared; _ } =
    let value =
      match Names.find declared module_.members with
      | Module module_ -> Module (shown ~hides:true module_)
      | Functor_in functor_ -> Functor_in { functor_ with hides = true }
      | (Variable_of _ | Struct_in _ | Argument _) as value -> value
    in
    Names.add declared value members
  in
  let members =
    List.filter_map in_interface items |> List.fold ~init:Names.empty show
  in
  { module_ with members }

let files = Names.of_list [ ("x", Argument "x"); ("y", Argument "y") ]

(* The module of the file [name]. *)
let meaning_of name ~sees body =
  module_of body ~place:(File name) ~modules:[ name ] ~sees

(** {1 Random programs} *)

type random = { state : Random.State.t; mutable names : int }

let one_of { state; _ } = Choice.one_of state
let happens { state; _ } = Choice.happens state

let some_of random choices =
  if choices = [] then None else Some (one_of random choices)

let fresh random letter =
  random.names <- random.names + 1;
  Format.asprintf "%s%d" letter random.names

(* Every path in [names] that leads to a [wanted]. *)
let paths names wanted =
  let rec from ~depth names =
    Names.bindings names
    |> List.concat_map (fun (name, value) ->
        let here = if wanted value then [ [ name ] ] else [] in
        match value with
        | Module { members; _ } when depth > 0 ->
            here @ List.map (List.cons name) (from ~depth:(depth - 1) members)
        | Module _ | Variable_of _ | Struct_in _ | Functor_in _ | Argument _ ->
            here)
  in
  from ~depth:3 names

let is_variable = function Variable_of _ -> true | _ -> false
let is_struct = function Struct_in _ -> true | _ -> false
let is_module = function Module _ -> true | _ -> false
let is_functor = function Functor_in _ -> true | _ -> false
let is_argument = function Argument _ -> true | _ -> false

let add_item ~sees item =
  let ({ members; _ } : module_) =
    module_of { items = [ item ]; uses = [] } ~place:(File "") ~modules:[] ~sees
  in
  Names.union (fun _ _ inner -> Some inner) sees members

(* A body that has [first] and then up to [size] random declarations. The names in
   a functor are found by applying it to `x`, as they lead to the same
   declarations for any other argument. If the body has a counter in [first], its
   `go` starts with adding up those of the functors around it. *)
let rec body random ~sees ~depth ~size first =
  let counters =
    paths sees is_variable
    |> List.filter (function [ _ ] -> true | _ -> false)
  in
  let argument sees = one_of random (List.concat (paths sees is_argument)) in
  let random_item sees =
    match
      one_of random
        [ `Functor; `Functor; `Apply; `Apply; `Apply; `Alias; `Struct; `Struct ]
    with
    | `Struct ->
        let next = some_of random (paths sees is_struct) in
        Some (Struct { name = fresh random "t"; key_of = argument sees; next })
    | `Functor when depth < 3 -> Some (functor_ random ~sees ~depth)
    | `Functor | `Apply ->
        some_of random (paths sees is_functor)
        |> Option.map (fun functor_ ->
            Application
              {
                name = fresh random "m";
                hides = happens random ~percent:15;
                functor_;
                argument = argument sees;
              })
    | `Alias ->
        some_of random
          (paths sees (fun value -> is_module value || is_functor value))
        |> Option.map (fun path -> Alias { name = fresh random "a"; path })
  in
  let add (sees, items) _ =
    match random_item sees with
    | Some item -> (add_item ~sees item, item :: items)
    | None -> (sees, items)
  in
  let sees =
    List.fold ~init:sees (fun sees item -> add_item ~sees item) first
  in
  let sees, items = List.fold ~init:(sees, []) add (List.init size Fun.id) in
  let use _ =
    match one_of random [ `Assign; `Run; `Run; `Use_argument ] with
    | `Assign ->
        some_of random (paths sees is_variable)
        |> Option.map (fun into ->
            let reads =
              Option.to_list (some_of random (paths sees is_variable))
            in
            Assign { into; reads })
    | `Run ->
        some_of random (paths sees is_module)
        |> Option.map (fun path -> Run path)
    | `Use_argument -> Some (Use_argument (argument sees))
  in
  {
    items = first @ List.rev items;
    uses =
      List.filter_map
        (function
          | Variable name -> Some (Assign { into = [ name ]; reads = counters })
          | Struct _ | Functor _ | Application _ | Alias _ -> None)
        first
      @ List.filter_map use (List.init 4 Fun.id);
  }

and functor_ random ~sees ~depth =
  let name = fresh random "f" in
  let parameter = one_of random [ "e"; fresh random "e" ] in
  let sees = Names.add parameter (Argument "x") sees in
  Functor
    {
      name;
      parameter;
      hides = happens random ~percent:15;
      body =
        body random ~sees ~depth:(depth + 1) ~size:5
          [ Variable (fresh random "n") ];
    }

type program = {
  lib : body;
  has_interface : bool;  (** whether there is a `lib.clmi` *)
  main : body;
  same : (path * path) list;  (** structs that `main` takes for one *)
  different : int;  (** how many of these are two *)
  module_ : module_;  (** what `main` is *)
}

let place_of names path =
  match find names path with
  | Struct_in { place; _ } -> place
  | Variable_of _ | Functor_in _ | Module _ | Argument _ ->
      failwith "a struct that is none"

let program seed =
  let random = { state = Random.State.make [| seed |]; names = 0 } in
  let lib = body random ~sees:files ~depth:0 ~size:5 [] in
  let has_interface = happens random ~percent:30 in
  let lib_module = meaning_of "lib" ~sees:files lib in
  let lib_shown =
    if has_interface then behind_interface lib.items lib_module else lib_module
  in
  let sees = Names.add "lib" (Module lib_shown) files in
  let main =
    body random ~sees ~depth:0 ~size:10
      [ Struct { name = "own"; key_of = "x"; next = None } ]
  in
  let ({ members; _ } as module_) = meaning_of "main" ~sees main in
  let sees = Names.union (fun _ _ inner -> Some inner) sees members in
  let structs = paths sees is_struct in
  let has_mistakes = happens random ~percent:50 in
  let is_one (a, b) = place_of sees a = place_of sees b in
  let last path = List.hd (List.rev path) in
  let several =
    List.filter
      (fun a ->
        List.exists
          (fun b ->
            String.equal (last a) (last b) && not (List.equal String.equal a b))
          structs)
      structs
  in
  let pair _ =
    let a = one_of random (if several = [] then structs else several) in
    let one, others =
      List.filter (fun b -> String.equal (last a) (last b)) structs
      |> List.map (fun b -> (a, b))
      |> List.partition is_one
    in
    one_of random (if has_mistakes then one @ others else one)
  in
  let same = List.init 6 pair in
  {
    lib;
    has_interface;
    main;
    same;
    (* Counted once, to compare with what is reported. *)
    different =
      (List.length [@alert "-slow_search"])
        (List.filter (fun pair -> not (is_one pair)) same);
    module_;
  }

let includes =
  {|module type Any { type Key; void num(); }
module type Runs { void go(); }
module x = #include "x";
module y = #include "y";
|}

(* The files of a program. Each `same` in `main.clm` is an error if its two
   structs are not one. *)
let sources { lib; has_interface; main; same; _ } =
  let same_line index (a, b) =
    Format.asprintf "%s* same%d(%s* p) { return p; }" (path_text a) index
      (path_text b)
  in
  [
    ("x.clm", {|type Key = int;
void num() {}
|});
    ("y.clm", {|type Key = long;
void num() {}
|});
    ( "lib.clm",
      (if has_interface then "" else includes) ^ lines (body_lines lib) );
    ( "main.clm",
      Format.asprintf
        {|module lib = #include "lib";
%s%s%sint main() {
    go();
    return 0;
}
|}
        includes
        (lines (body_lines main))
        (lines (List.mapi same_line same)) );
  ]
  @
  if has_interface then
    [
      ( "lib.clmi",
        Format.asprintf "%s%svoid go();\n" includes
          (lines
             (List.filter_map in_interface lib.items
             |> List.map (fun { line; _ } -> line))) );
    ]
  else []

(** {1 The Core of a program} *)

exception Wrong of string

let wrong text = raise (Wrong text)

(* The functions and variables that the body of [fn] names, in order. *)
let used_by fn =
  let used = ref [] in
  let global (global : Core.global) =
    (match global with
    | Native symbol -> used := symbol :: !used
    | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ ->
        wrong "something of C");
    global
  in
  let _ : Core.fn =
    Core_map.fn
      {
        abstract = (fun symbol -> Core_type.unqualified (Abstract symbol));
        body = Fun.id;
        global;
        constant = Fun.id;
      }
      fn
  in
  List.rev !used

module Symbols = Symbol.Map

module Things = Map.Make (struct
  type t = function_or_variable

  let compare = Stdlib.compare
end)

let path_of symbol =
  Symbol.Module_id.name (Symbol.module_id symbol)
  :: Symbol.Owner.path (Symbol.owner symbol)
  @ [ Symbol.name symbol ]

(* Goes from the `main` in the functions [main] through all that it leads to,
   where [module_] is what the file `main.clm` has to be. Each thing has to have
   one symbol wherever it is used, and no other thing can have that. *)
let compare_core ~lib ~main module_ =
  let functions_of =
    List.concat_map (fun ({ functions; _ } : Core.t) -> functions)
  in
  let functions =
    functions_of (lib @ main)
    |> List.map (fun ({ symbol; _ } as fn : Core.fn) -> (symbol, fn))
    |> Symbols.of_list
  in
  let things = ref Things.empty and symbols = ref Symbols.empty in
  let is_new thing symbol =
    match (Things.find_opt thing !things, Symbols.find_opt symbol !symbols) with
    | None, None ->
        let path = path_of symbol in
        if not (List.equal String.equal path (thing.modules @ [ thing.name ]))
        then
          wrong
            (Format.asprintf "`%s` of %s is called `%s` in the Core" thing.name
               (path_text thing.modules) (path_text path));
        things := Things.add thing symbol !things;
        symbols := Symbols.add symbol thing !symbols;
        true
    | Some known, Some _ when Symbol.equal known symbol -> false
    | Some _, _ | None, Some _ ->
        wrong
          (Format.asprintf "`%s` of %s is another one in the Core" thing.name
             (path_text thing.modules))
  in
  let rec compare_all goes symbols =
    if List.compare_lengths goes symbols <> 0 then
      wrong "a `go` that uses more or less than it should";
    List.iter2 compare_one goes symbols
  and compare_one used symbol =
    match used with
    | Used thing -> ignore (is_new thing symbol)
    | Goes { modules; goes; _ } ->
        if is_new { modules; name = "go" } symbol then
          compare_function (Lazy.force goes) symbol
  and compare_function goes symbol =
    match Symbols.find_opt symbol functions with
    | Some fn -> compare_all goes (used_by fn)
    | None -> wrong "a `go` that has no code"
  in
  let is_main ({ symbol; _ } : Core.fn) =
    String.equal (Symbol.name symbol) "main"
  in
  match List.map used_by (List.filter is_main (functions_of main)) with
  | [ used ] -> compare_all [ Goes module_ ] used
  | [] | _ :: _ -> wrong "not one `main`"

let check ({ different; module_; _ } as program) =
  if Sys.file_exists "lib.clmi" then Sys.remove "lib.clmi";
  List.iter (fun (name, text) -> Checked.write name text) (sources program);
  match (Checked.lower "lib.clm", Checked.lower "main.clm") with
  | Ok lib, Ok main when different = 0 -> compare_core ~lib ~main module_
  | Ok _, Ok _ -> wrong "two structs are taken for one"
  | Ok _, Error (Rejected { messages; _ })
    when List.for_all (String.equal "mismatched types") messages
         && List.compare_length_with messages different = 0 ->
      ()
  | Error verdict, _ | _, Error verdict -> (
      match verdict with
      | Rejected { report; _ } -> wrong report
      | Raised exception_ -> wrong exception_
      | Accepted -> failwith "a program with no Core")

let%expect_test "each name in a random program is what it has to be" =
  let count (right, wrong) seed =
    let program = program seed in
    match check program with
    | () ->
        if program.different = 0 then (right + 1, wrong) else (right, wrong + 1)
    | exception e ->
        Format.printf "%s@." (Printexc.to_string e);
        List.iter
          (fun (name, text) -> Format.printf "--- %s@.%s" name text)
          (sources program);
        (right, wrong)
  in
  let right, wrong =
    Checked.in_new_directory (fun () ->
        List.fold ~init:(0, 0) count (List.init 80 (fun index -> 150 + index)))
  in
  Format.printf "%d right, %d that take two structs for one@." right wrong;
  [%expect {| 69 right, 11 that take two structs for one |}]
