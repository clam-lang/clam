(* Structs that lead to each other, some of which `lib.clmi` hides, and `extern`
   declarations that pass them to C:

     // lib.clmi                            // main.clm
     type S0;                               module lib = #include "lib";
     type S1 = struct {
         int n;                             extern void f0(lib::S2* s);
         void(S0)* m0;                      extern void f1(lib::S0 s);
     };                                     extern lib::S1* f2;
     type S2 = struct {
         int n;
         S1*? m0;
     };

   There has to be an error at `f0`, which is the first to lead to the `m0` of
   `S1`, and at `f1`, but none at `f2`. This is found here from how the program was
   made, and compared with what the compiler says. *)

open Choice
module Ids = Set.Make (Int)

type member =
  | Pointer of int
  | Optional of int
  | Pointers of int
  | Takes_pointer of int
  | Returns_pointer of int
  | Takes of int
  | Cannot_be_called of string

type struct_ = { is_hidden : bool; members : member list }
type use = By_value | By_pointer
type place = Parameter | Result | Variable

let member_text index member =
  let format = Format.asprintf in
  match member with
  | Pointer id -> format "S%d* m%d;" id index
  | Optional id -> format "S%d*? m%d;" id index
  | Pointers id -> format "S%d*?[2] m%d;" id index
  | Takes_pointer id -> format "void(S%d*)* m%d;" id index
  | Returns_pointer id -> format "S%d*?(int)* m%d;" id index
  | Takes id -> format "void(S%d)* m%d;" id index
  | Cannot_be_called ty -> format "%s m%d;" ty index

let a_member random ~count =
  let id = below random count in
  match below random 7 with
  | 0 -> Pointer id
  | 1 -> Optional id
  | 2 -> Pointers id
  | 3 -> Takes_pointer id
  | 4 -> Returns_pointer id
  | 5 -> Takes id
  | _ ->
      if happens random ~percent:60 then Pointer id
      else
        Cannot_be_called
          (one_of random
             [ "void(int[4])*"; "int[2](int)*?"; "void(int, long[3])*[2]" ])

let a_struct random ~count =
  {
    is_hidden = happens random ~percent:30;
    members = List.init (below random 4) (fun _ -> a_member random ~count);
  }

let definition id { members; _ } =
  "int n;" :: List.mapi member_text members
  |> List.map (fun text -> "    " ^ text ^ "\n")
  |> String.concat ""
  |> Format.asprintf "type S%d = struct {\n%s};\n" id

let interface structs =
  List.mapi
    (fun id struct_ ->
      if struct_.is_hidden then Format.asprintf "type S%d;\n" id
      else definition id struct_)
    structs
  |> String.concat ""

let implementation structs =
  List.mapi
    (fun id struct_ -> if struct_.is_hidden then definition id struct_ else "")
    structs
  |> String.concat ""

let extern_text index (id, use, place) =
  let star = match use with By_value -> "" | By_pointer -> "*" in
  match place with
  | Parameter -> Format.asprintf "extern void f%d(lib::S%d%s s);" index id star
  | Result -> Format.asprintf "extern lib::S%d%s f%d();" id star index
  | Variable -> Format.asprintf "extern lib::S%d%s f%d;" id star index

let an_extern random ~count =
  let id = below random count in
  if happens random ~percent:30 then
    (id, By_value, one_of random [ Parameter; Result ])
  else (id, By_pointer, one_of random [ Parameter; Result; Variable ])

(* The structs that are new to [seen] and that C can get to from [id], and whether
   one of them has a member that C cannot call. *)
let rec reached structs (seen, is_wrong) id =
  let { is_hidden; members } = List.nth structs id in
  if is_hidden || Ids.mem id seen then (seen, is_wrong)
  else
    List.fold
      ~init:(Ids.add id seen, is_wrong)
      (fun (seen, is_wrong) -> function
        | Pointer id
        | Optional id
        | Pointers id
        | Takes_pointer id
        | Returns_pointer id ->
            reached structs (seen, is_wrong) id
        | Takes id ->
            let { is_hidden; _ } = List.nth structs id in
            reached structs (seen, is_wrong || is_hidden) id
        | Cannot_be_called _ -> (seen, true))
      members

let first_extern_line = 3

let wrong_lines structs externs =
  let add (seen, lines) (index, (id, use, _)) =
    let { is_hidden; _ } = List.nth structs id in
    let seen, leads_to_wrong = reached structs (seen, false) id in
    let is_wrong =
      match use with
      | By_value -> is_hidden || leads_to_wrong
      | By_pointer -> leads_to_wrong
    in
    (seen, if is_wrong then Ids.add (index + first_extern_line) lines else lines)
  in
  let _, lines =
    List.mapi (fun index extern -> (index, extern)) externs
    |> List.fold ~init:(Ids.empty, Ids.empty) add
  in
  lines

(* The lines of `main.clm` in a report, which has `main.clm:3:17` for each error.
   An error in another file is a mistake here. *)
let reported_lines report =
  String.split_on_char '\n' report
  |> List.filter_map (fun line ->
      match String.split_on_char ':' line with
      | [ file; number; _ ] when String.ends_with ~suffix:".clm" file ->
          if String.ends_with ~suffix:" main.clm" file then
            Some (int_of_string number)
          else failwith report
      | _ -> None)
  |> Ids.of_list

let check_program seed =
  let random = Random.State.make [| seed |] in
  let count = 2 + below random 10 in
  let structs = List.init count (fun _ -> a_struct random ~count) in
  let externs =
    List.init (1 + below random 10) (fun _ -> an_extern random ~count)
  in
  Checked.write "lib.clmi" (interface structs);
  Checked.write "lib.clm" (implementation structs);
  Checked.write "main.clm"
    ({|module lib = #include "lib";

|}
    ^ (List.mapi extern_text externs |> String.concat "\n")
    ^ "\n");
  let expected = wrong_lines structs externs in
  let found =
    match Checked.check [ "lib.clm"; "main.clm" ] with
    | Accepted -> Ids.empty
    | Rejected { report; _ } -> reported_lines report
    | Raised said -> failwith (Format.asprintf "%d: %s" seed said)
  in
  if not (Ids.equal expected found) then
    failwith (Format.asprintf "%d: the errors are at other lines" seed);
  Ids.cardinal expected

let%expect_test
    "each member that C cannot call is reported where it is first reached" =
  let wrong =
    Checked.in_new_directory (fun () -> List.init 200 check_program)
  in
  let programs = List.length (List.filter (fun count -> count > 0) wrong) in
  Format.printf "%d programs with an error, %d errors" programs
    (List.fold ~init:0 ( + ) wrong);
  [%expect {| 108 programs with an error, 168 errors |}]
