(* Programs where a file gets the types of its own functors back from functors in
   another file:

     // lib.clmi                           // user.clm
     module f0(elem : Any) : SetOf;        module lib = #include "lib";
                                           module g0(p : lib::sigs::Any) {
     // lib.clm                                module m0 = lib::f0(p);
     module user = #include "user";        }
     module f0(e : sigs::Any) {
         type T = struct { int is_f0; e::Key*? key; };
         ...
     }
     module m1 = user::g0(x);
     module m2 = f0(x);
     void use() {
         m1::m0::T* t = m2::get();
         t.is_f0 = 1;
     }

   `user.clm` only knows `T` as an abstract type. In `lib.clm` it is the struct,
   and `m1::m0::T` is `m2::T`, as both are `f0` applied to `x`. [members_of] works
   out what each path leads to, without the compiler. Then some of the assignments
   are between two different types, and each of those has to be an error, while
   everything else is right. The programs are the same in each run. *)

module Names = Map.Make (String)

(** {1 Programs} *)

type functor_ =
  | Declared of int  (** `f0`, of `lib.clmi` *)
  | Of_user of int  (** `g0`, of `user.clm` *)
  | Of_definition of int  (** `h0`, that only `lib.clm` has *)

type application = { name : string; functor_ : functor_; argument : string }
type file = User | Definition

type bodies = {
  declared : application list list;  (** what each `f` applies, in order *)
  of_user : application list list;
  of_definition : application list list;
}

(** {1 What a path leads to} *)

type set = { functor_index : int; argument : string }
(** What makes the `T` of a module: two are one type if these are equal. *)

type module_ = { set : set option; members : module_ Names.t }

(* What the functors of [bodies] make, as [file] sees it. What an `f` has besides
   `T` and `get` is only seen where `lib.clm` applies it by itself. *)
let rec made bodies ~file { functor_; argument; name = _ } =
  let members applications ~file =
    List.map
      (fun (application : application) ->
        let argument =
          if String.equal application.argument "p" then argument
          else application.argument
        in
        (application.name, made bodies ~file { application with argument }))
      applications
    |> Names.of_list
  in
  match functor_ with
  | Declared index ->
      let members =
        match file with
        | Definition -> members (List.nth bodies.declared index) ~file
        | User -> Names.empty
      in
      { set = Some { functor_index = index; argument }; members }
  | Of_user index ->
      {
        set = None;
        members = members (List.nth bodies.of_user index) ~file:User;
      }
  | Of_definition index ->
      {
        set = None;
        members = members (List.nth bodies.of_definition index) ~file;
      }

let rec sets_in path { set; members } =
  let here = Option.map (fun set -> (path, set)) set |> Option.to_list in
  Names.bindings members
  |> List.concat_map (fun (name, module_) ->
      sets_in (path ^ "::" ^ name) module_)
  |> List.append here

let sets bodies applications =
  List.concat_map
    (fun (application : application) ->
      made bodies ~file:Definition application |> sets_in application.name)
    applications

(** {1 Text} *)

let functor_text ~file functor_ =
  match (functor_, file) with
  | Declared index, User -> Format.asprintf "lib::f%d" index
  | Declared index, Definition -> Format.asprintf "f%d" index
  | Of_user index, User -> Format.asprintf "g%d" index
  | Of_user index, Definition -> Format.asprintf "user::g%d" index
  | Of_definition index, _ -> Format.asprintf "h%d" index

let application_text ~file { name; functor_; argument } =
  Format.asprintf "module %s = %s(%s);\n" name
    (functor_text ~file functor_)
    argument

let applications_text ~file applications =
  String.concat "" (List.map (application_text ~file) applications)

type assignment = { into : string * set; from : string * set }

let is_wrong { into = _, into; from = _, from } = into <> from

(* It also uses a member that only the struct of that functor has. *)
let assignment_text index { into = into, { functor_index; _ }; from = from, _ }
    =
  Format.asprintf "%s::T* t%d = %s::get();\nt%d.is_f%d = 1;\n" into index from
    index functor_index

let use_text assignments =
  "void use() {\n"
  ^ String.concat "" (List.mapi assignment_text assignments)
  ^ "}\n"

let declared_text index applications =
  let next =
    List.mapi
      (fun place { name; _ } -> Format.asprintf "%s::T*? next%d; " name place)
      applications
    |> String.concat ""
  in
  Format.asprintf
    {|module f%d(p : sigs::Any) {
%stype T = struct { int is_f%d; p::Key*? key; %s};
T the_only = {};
T* get() { return &the_only; }
}
|}
    index
    (applications_text ~file:Definition applications)
    index next

(** {1 Random programs} *)

type program = { sources : (string * string) list; wrong : int }

let applications random ~prefix ~count ~functors ~arguments =
  List.init count (fun index ->
      {
        name = Format.asprintf "%s%d" prefix index;
        functor_ = Choice.one_of random functors;
        argument = Choice.one_of random arguments;
      })

let assignments random sets =
  if List.is_empty sets then []
  else
    List.init 3 (fun _ ->
        let ((_, set) as into) = Choice.one_of random sets in
        let from =
          if Choice.happens random ~percent:10 then sets
          else List.filter (fun (_, other) -> other = set) sets
        in
        { into; from = Choice.one_of random from })

let program seed =
  let random = Random.State.make [| seed |] in
  let up_to count make = List.init count make in
  let arguments = [ "p"; "p"; "x"; "y" ] in
  let count = 2 in
  let declared =
    List.init count (fun index ->
        if index = 0 then []
        else
          applications random ~prefix:"i" ~count:(Choice.below random 2)
            ~functors:(up_to index (fun index -> Declared index))
            ~arguments)
  in
  let all_declared = up_to count (fun index -> Declared index) in
  let of_functors ~prefix ~others make =
    List.init count (fun index ->
        applications random ~prefix
          ~count:(1 + Choice.below random 2)
          ~functors:(others @ up_to index make)
          ~arguments)
  in
  let of_user =
    of_functors ~prefix:"m" ~others:all_declared (fun index -> Of_user index)
  in
  let user_and_declared =
    all_declared @ up_to count (fun index -> Of_user index)
  in
  let of_definition =
    of_functors ~prefix:"n" ~others:user_and_declared (fun index ->
        Of_definition index)
  in
  let bodies = { declared; of_user; of_definition } in
  let top =
    applications random ~prefix:"a" ~count:4
      ~functors:(user_and_declared @ up_to count (fun i -> Of_definition i))
      ~arguments:[ "x"; "y" ]
  in
  let user_top =
    applications random ~prefix:"u" ~count:2 ~functors:user_and_declared
      ~arguments:[ "x"; "y" ]
  in
  let sets_of_user =
    List.concat_map
      (fun (application : application) ->
        made bodies ~file:User application
        |> sets_in ("user::" ^ application.name))
      user_top
  in
  let in_functors =
    List.map
      (fun body -> (body, assignments random (sets bodies body)))
      of_definition
  in
  let at_top = assignments random (sets bodies top @ sets_of_user) in
  let functor_with ~prefix index text =
    Format.asprintf "module %s%d(p : %s) {\n%s}\n" prefix index
      (if String.equal prefix "g" then "lib::sigs::Any" else "sigs::Any")
      text
  in
  let includes = "module x = #include \"x\";\nmodule y = #include \"y\";\n" in
  let definition =
    includes ^ "module user = #include \"user\";\n"
    ^ String.concat "" (List.mapi declared_text declared)
    ^ String.concat ""
        (List.mapi
           (fun index (body, assignments) ->
             applications_text ~file:Definition body ^ use_text assignments
             |> functor_with ~prefix:"h" index)
           in_functors)
    ^ applications_text ~file:Definition top
    ^ use_text at_top
  in
  let user =
    includes ^ "module lib = #include \"lib\";\n"
    ^ String.concat ""
        (List.mapi
           (fun index body ->
             applications_text ~file:User body |> functor_with ~prefix:"g" index)
           of_user)
    ^ applications_text ~file:User user_top
  in
  let interface =
    "module sigs = #include \"sigs\";\nusing module sigs;\n"
    ^ String.concat ""
        (List.init count (Format.asprintf "module f%d(elem : Any) : SetOf;\n"))
    ^ "void use();\n"
  in
  {
    sources =
      [ ("lib.clmi", interface); ("lib.clm", definition); ("user.clm", user) ];
    wrong =
      List.length
        (List.filter is_wrong
           (at_top @ List.concat_map (fun (_, uses) -> uses) in_functors));
  }

(** {1 The comparison} *)

let main =
  {|module lib = #include "lib";
int main() {
    lib::use();
    return 0;
}
|}

(* What is wrong with what the compiler does, if anything. *)
let mistake { sources; wrong } =
  List.iter (fun (name, text) -> Checked.write name text) sources;
  match (Checked.lower "lib.clm", Checked.lower "user.clm") with
  | Ok _, Ok _ when wrong = 0 -> (
      match Checked.compile ~root:"main.clm" [ "lib.clm"; "user.clm" ] with
      | Ok _ -> None
      | Error report -> Some report)
  | Ok _, Ok _ -> Some "two different types are taken for one"
  | Error (Rejected { messages; _ }), _
    when wrong > 0
         && List.for_all (String.equal "mismatched types") messages
         && List.length messages = wrong ->
      None
  | Error verdict, _ | _, Error verdict -> (
      match verdict with
      | Rejected { report; _ } -> Some report
      | Raised exception_ -> Some exception_
      | Accepted -> failwith "a program with no Core")

let%expect_test "a file knows what its functors make in others" =
  let check (right, wrong) seed =
    let program = program seed in
    match mistake program with
    | None when program.wrong = 0 -> (right + 1, wrong)
    | None -> (right, wrong + 1)
    | Some said ->
        Format.printf "program %d: %s@." seed said;
        List.iter
          (fun (name, text) -> Format.printf "--- %s@.%s" name text)
          program.sources;
        (right, wrong)
  in
  let right, wrong =
    Checked.in_new_directory (fun () ->
        Checked.write "sigs.clm"
          "module type Any { type Key; }\n\
           module type SetOf { type T; T* get(); }\n";
        Checked.write "x.clm" "type Key = int;\n";
        Checked.write "y.clm" "type Key = bool;\n";
        Checked.write "main.clm" main;
        List.fold ~init:(0, 0) check (List.init 60 Fun.id))
  in
  Format.printf "%d right, %d with types that differ@." right wrong;
  [%expect {| 41 right, 19 with types that differ |}]
