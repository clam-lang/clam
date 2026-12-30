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

let module_id name =
  let file = Path.of_string (Format.asprintf "/%s" name) in
  Symbol.Module_id.of_file ~project_root:(Path.of_string "/") file

(* The modules that the programs include. Two of them have a mistake of their own:
   one is missing, and one has a module in it that is not known. *)
let rec include_ ~interface = function
  | Modules.Headers _ -> Modules.Not_found
  | Module name -> (
      let read src =
        let module_, _ =
          Modules.of_implementation (module_id name) ~interface:None
            ~include_:(include_ ~interface) (parse src)
        in
        Modules.Included module_
      in
      match name with
      | "one" | "two" -> read "type T = int; T* make() { return nullptr; }"
      | "users" -> read {|module inner = #include "one";|}
      | "bad" -> read "module inner = no_such_module;"
      | "a" -> (
          match interface with
          | Some interface -> Included interface
          | None -> Not_found)
      | _ -> Not_found)

(* Whether [program] is right. *)
let is_right { clmi; clm } =
  let lib = module_id "lib" in
  let interface, in_interface =
    Modules.of_interface lib ~include_:(include_ ~interface:None) (parse clmi)
  in
  let _, in_implementation =
    Modules.of_implementation lib ~interface:(Some interface)
      ~include_:(include_ ~interface:(Some interface))
      (parse clm)
  in
  match in_interface @ in_implementation with [] -> true | _ :: _ -> false

let one_of random choices =
  List.nth choices (Random.State.int random (List.length choices))

let happens random ~percent = Random.State.int random 100 < percent

let shuffled random items =
  List.map (fun item -> (Random.State.bits random, item)) items
  |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
  |> List.map (fun (_, item) -> item)

(* `Shape`, or `{ module inner = t; }` for the `t` of the interface. *)
type kind = Shape | Holder

(* What a definition can name, which is mostly what is defined above it. Some
   programs have [mistakes] of other kinds too. *)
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
  let from_interface = if mistakes then [ "a::t"; "a::u" ] else [] in
  let choices =
    match kind with
    | Shape ->
        (if mistakes then [ "two" ] else []) @ from_interface @ shapes @ shapes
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
    let ({ clmi; clm } as program) = program seed in
    match is_right program with
    | true -> (right + 1, wrong)
    | false -> (right, wrong + 1)
    | exception e ->
        Format.printf {|%s
--- lib.clmi
%s--- lib.clm
%s
|}
          (Printexc.to_string e) clmi clm;
        (right, wrong)
  in
  let right, wrong = List.fold ~init:(0, 0) count (List.init 2000 Fun.id) in
  Format.printf "%d right, %d wrong@." right wrong;
  [%expect {| 438 right, 1562 wrong |}]
