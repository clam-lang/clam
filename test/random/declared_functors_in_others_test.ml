(* Programs where a file gets the types of its own functors back from functors in
   another file:

     // lib.clmi                           // user.clm
     module f0(elem : Any) : SetOf;        module lib = #include "lib";
                                           module g0(p : lib::sigs::Any) {
     // lib.clm                                module k(q : lib::sigs::Any) {
     module user = #include "user";                module o0 = lib::f0(q);
     module f0(e : sigs::Any) {                }
         type T = struct {                     module m0 = k(p);
             int is_f0;                        module m1 = m0;
             int count;                    }
             e::Key*? key;
         };                                // main.clm
         ...                               module lib = #include "lib";
     }                                     module user = #include "user";
     module a0 = user::g0(x);              module a0 = user::g0(x);
     module a1 = f0(x);                    module a1 = lib::f0(x);
     int use() {                           int main() {
         a0::m1::o0::T* t = a1::get();         a0::m0::o0::T* t = a1::get();
         t.is_f0 = 1;                          return lib::use();
         expect(t.count, 1);               }
         ...
     }

   `user.clm` and `main.clm` only know `T` as an abstract type. In `lib.clm` it is
   the struct. In all of them `a0::m0::o0::T` is `a1::T`, as both are `f0` applied
   to `x`. Each application has a variable of its own, whose `count` says how often
   its `get` was called. An alias, as `m1` is one of `m0`, has none.

   [made] works out what each path leads to, without the compiler. Then some of the
   assignments are between two different types, and each of those has to be an
   error, while everything else is right. A program that is right is run, and each
   `count` has to be the one that is expected. The programs are the same in each
   run. *)

module Names = Map.Make (String)

(** {1 Programs} *)

type functor_ =
  | Declared of int  (** `f0`, of `lib.clmi` *)
  | Of_user of int  (** `g0`, of `user.clm` *)
  | Of_definition of int  (** `h0`, that only `lib.clm` has *)
  | Inside  (** `k`, in the body that applies it *)

type item =
  | Application of { name : string; functor_ : functor_; argument : string }
  | Alias of { name : string; of_ : string }

type body = {
  inside : item list option;  (** what `k` has in it, if there is one *)
  items : item list;
}

type file = User | Definition | Main

type bodies = {
  declared : body list;  (** those of each `f`, in order *)
  of_user : body list;
  of_definition : body list;
}

let name_of = function Application { name; _ } | Alias { name; _ } -> name

(** {1 What a path leads to} *)

type set = { functor_index : int; argument : string }
(** What makes the `T` of a module: two are one type if these are equal. *)

type instance = { set : set; mutable count : int }
type module_ = { instance : instance option; members : module_ Names.t }

(* What [items] make, as [file] sees it. [real] is what an argument is there, as
   `x` for the `p` of the functor around them, and [inside] what is in `k`. What
   an `f` has besides `T` and `get` is only seen where `lib.clm` applies it by
   itself. *)
let rec made bodies ~file ~real ~inside items =
  let of_body index ~argument ~file bodies_of =
    let real written = if String.equal written "p" then argument else written in
    (* A random program has a few bodies. *)
    let { inside; items } =
      (List.nth [@alert "-slow_search"]) bodies_of index
    in
    made bodies ~file ~real ~inside items
  in
  let applied functor_ ~argument =
    match functor_ with
    | Declared index ->
        let members =
          match file with
          | Definition -> of_body index ~argument ~file bodies.declared
          | User | Main -> Names.empty
        in
        let set = { functor_index = index; argument } in
        { instance = Some { set; count = 0 }; members }
    | Of_user index ->
        {
          instance = None;
          members = of_body index ~argument ~file:User bodies.of_user;
        }
    | Of_definition index ->
        {
          instance = None;
          members = of_body index ~argument ~file bodies.of_definition;
        }
    | Inside ->
        let real written =
          if String.equal written "q" then argument else real written
        in
        {
          instance = None;
          members = made bodies ~file ~real ~inside:None (Option.get inside);
        }
  in
  let add members = function
    | Application { name; functor_; argument } ->
        Names.add name (applied functor_ ~argument:(real argument)) members
    | Alias { name; of_ } -> Names.add name (Names.find of_ members) members
  in
  List.fold ~init:Names.empty add items

let rec instances_in path { instance; members } =
  let here = Option.map (fun one -> (path, one)) instance |> Option.to_list in
  here @ instances ~prefix:(path ^ "::") members

and instances ~prefix members =
  Names.bindings members
  |> List.concat_map (fun (name, module_) ->
      instances_in (prefix ^ name) module_)

(** {1 Text} *)

let functor_text ~file functor_ =
  match (functor_, file) with
  | Declared index, (User | Main) -> Format.asprintf "lib::f%d" index
  | Declared index, Definition -> Format.asprintf "f%d" index
  | Of_user index, User -> Format.asprintf "g%d" index
  | Of_user index, (Definition | Main) -> Format.asprintf "user::g%d" index
  | Of_definition index, _ -> Format.asprintf "h%d" index
  | Inside, _ -> "k"

let item_text ~file = function
  | Application { name; functor_; argument } ->
      Format.asprintf "module %s = %s(%s);\n" name
        (functor_text ~file functor_)
        argument
  | Alias { name; of_ } -> Format.asprintf "module %s = %s;\n" name of_

let items_text ~file items = String.concat "" (List.map (item_text ~file) items)
let any = function User -> "lib::sigs::Any" | Definition | Main -> "sigs::Any"

let body_text ~file { inside; items } =
  let inside =
    Option.map
      (fun items ->
        Format.asprintf "module k(q : %s) {\n%s}\n" (any file)
          (items_text ~file items))
      inside
  in
  Option.value inside ~default:"" ^ items_text ~file items

let functor_with ~file ~name text =
  Format.asprintf "module %s(p : %s) {\n%s}\n" name (any file) text

let declared_text index ({ items; _ } as body) =
  let next =
    List.mapi
      (fun place item ->
        Format.asprintf "%s::T*? next%d; " (name_of item) place)
      items
    |> String.concat ""
  in
  Format.asprintf
    {|%stype T = struct { int is_f%d; int count; p::Key*? key; %s};
T the_only = {};
T* get() {
the_only.count += 1;
return &the_only;
}
|}
    (body_text ~file:Definition body)
    index next
  |> functor_with ~file:Definition ~name:(Format.asprintf "f%d" index)

(** {1 Assignments} *)

type assignment = { into : string * instance; from : string * instance }

let is_wrong { into = _, into; from = _, from } = into.set <> from.set

let assignment_text index { into = into, _; from = from, _ } =
  Format.asprintf "%s::T* t%d = %s::get();\n" into index from

(* It also uses a member that only the struct of that functor has. *)
let member_text index { into = _, { set = { functor_index; _ }; _ }; from = _ }
    =
  Format.asprintf "t%d.is_f%d = 1;\n" index functor_index

let lines_of assignments line = String.concat "" (List.mapi line assignments)

(* The assignments in the order in which they run, as this counts each call. *)
let counted_text assignments =
  lines_of assignments (fun index ({ from = _, from; _ } as assignment) ->
      from.count <- from.count + 1;
      assignment_text index assignment
      ^ member_text index assignment
      ^ Format.asprintf "expect(t%d.count, %d);\n" index from.count)

(** {1 Random programs} *)

type program = {
  sources : (string * string) list;
  wrong_in_definition : int;
  wrong_in_main : int;
}

let items random ~prefix ~count ~functors ~arguments =
  let add items index =
    let name = Format.asprintf "%s%d" prefix index in
    let item =
      if (not (List.is_empty items)) && Choice.happens random ~percent:20 then
        Alias { name; of_ = name_of (Choice.one_of random items) }
      else
        Application
          {
            name;
            functor_ = Choice.one_of random functors;
            argument = Choice.one_of random arguments;
          }
    in
    item :: items
  in
  List.fold ~init:[] add (List.init count Fun.id) |> List.rev

let assignments random instances ~count ~percent_wrong =
  if List.is_empty instances then []
  else
    List.init count (fun _ ->
        let ((_, { set; _ }) as into) = Choice.one_of random instances in
        let from =
          if Choice.happens random ~percent:percent_wrong then instances
          else List.filter (fun (_, other) -> other.set = set) instances
        in
        { into; from = Choice.one_of random from })

let program seed =
  let random = Random.State.make [| seed |] in
  let up_to count make = List.init count make in
  let arguments = [ "p"; "p"; "x"; "y" ] in
  let count = 2 in
  let declared =
    List.init count (fun index ->
        let items =
          if index = 0 then []
          else
            items random ~prefix:"i" ~count:(Choice.below random 2)
              ~functors:(up_to index (fun index -> Declared index))
              ~arguments
        in
        { inside = None; items })
  in
  let all_declared = up_to count (fun index -> Declared index) in
  let of_functors ~prefix ~others make =
    List.init count (fun index ->
        let functors = others @ up_to index make in
        let inside =
          if Choice.happens random ~percent:40 then
            Some
              (items random ~prefix:"o"
                 ~count:(1 + Choice.below random 2)
                 ~functors ~arguments:("q" :: "q" :: arguments))
          else None
        in
        let functors =
          if Option.is_some inside then Inside :: Inside :: functors
          else functors
        in
        let items =
          items random ~prefix
            ~count:(1 + Choice.below random 2)
            ~functors ~arguments
        in
        { inside; items })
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
  let top ~prefix ~count functors =
    items random ~prefix ~count ~functors ~arguments:[ "x"; "y" ]
  in
  let in_definition =
    top ~prefix:"a" ~count:4
      (user_and_declared @ up_to count (fun i -> Of_definition i))
  in
  let in_user = top ~prefix:"u" ~count:2 user_and_declared in
  let in_main = top ~prefix:"b" ~count:2 user_and_declared in
  let at_top ~file ~prefix items =
    made bodies ~file ~real:Fun.id ~inside:None items |> instances ~prefix
  in
  let of_user_top = at_top ~file:User ~prefix:"user::" in_user in
  (* Only one file has mistakes, as an error in one hides those in the other. *)
  let percent_in_definition, percent_in_main =
    Choice.one_of random [ (10, 0); (10, 0); (0, 20) ]
  in
  let in_functors =
    List.map
      (fun ({ inside; items } as body) ->
        let instances =
          made bodies ~file:Definition ~real:Fun.id ~inside items
          |> instances ~prefix:""
        in
        ( body,
          assignments random instances ~count:3
            ~percent_wrong:percent_in_definition ))
      of_definition
  in
  let uses_in_main =
    assignments random ~count:3 ~percent_wrong:percent_in_main
      (at_top ~file:Main ~prefix:"" in_main @ of_user_top)
  in
  let uses_in_definition =
    assignments random ~count:4 ~percent_wrong:percent_in_definition
      (at_top ~file:Definition ~prefix:"" in_definition @ of_user_top)
  in
  let includes = "module x = #include \"x\";\nmodule y = #include \"y\";\n" in
  let main =
    includes
    ^ "module lib = #include \"lib\";\nmodule user = #include \"user\";\n"
    ^ items_text ~file:Main in_main
    ^ "int main() {\n"
    ^ lines_of uses_in_main (fun index ({ from = _, from; _ } as assignment) ->
        from.count <- from.count + 1;
        assignment_text index assignment)
    ^ "return lib::use();\n}\n"
  in
  let definition =
    includes ^ "module user = #include \"user\";\n"
    ^ String.concat "" (List.mapi declared_text declared)
    ^ String.concat ""
        (List.mapi
           (fun index (body, uses) ->
             Format.asprintf "%svoid use() {\n%s}\n"
               (body_text ~file:Definition body)
               (lines_of uses (fun index use ->
                    assignment_text index use ^ member_text index use))
             |> functor_with ~file:Definition
                  ~name:(Format.asprintf "h%d" index))
           in_functors)
    ^ items_text ~file:Definition in_definition
    ^ {|int unexpected = 0;
void expect(int count, int expected) {
if (count != expected) unexpected += 1;
}
int use() {
|}
    ^ counted_text uses_in_definition
    ^ "return unexpected;\n}\n"
  in
  let user =
    includes ^ "module lib = #include \"lib\";\n"
    ^ String.concat ""
        (List.mapi
           (fun index body ->
             body_text ~file:User body
             |> functor_with ~file:User ~name:(Format.asprintf "g%d" index))
           of_user)
    ^ items_text ~file:User in_user
  in
  let interface =
    "module sigs = #include \"sigs\";\nusing module sigs;\n"
    ^ String.concat ""
        (List.init count (Format.asprintf "module f%d(elem : Any) : SetOf;\n"))
    ^ "int use();\n"
  in
  (* Counted once, to compare with what is reported. *)
  let wrong uses =
    (List.length [@alert "-slow_search"]) (List.filter is_wrong uses)
  in
  {
    sources =
      [
        ("lib.clmi", interface);
        ("lib.clm", definition);
        ("user.clm", user);
        ("main.clm", main);
      ];
    wrong_in_definition =
      wrong
        (uses_in_definition
        @ List.concat_map (fun (_, uses) -> uses) in_functors);
    wrong_in_main = wrong uses_in_main;
  }

(** {1 The comparison} *)

let run () =
  match Checked.compile ~root:"main.clm" [ "lib.clm"; "user.clm" ] with
  | Error report -> Some report
  | Ok program -> (
      match Process.run_quietly (At program) [] ~errors:Hidden with
      | Exited 0 -> None
      | Exited _ ->
          Some "a `get` was not called on the variable that it has to be"
      | Killed_by _ -> Some "the program was killed")

(* What is wrong with what the compiler says of [file], if anything. *)
let mistake_in file ~wrong =
  match Checked.lower file with
  | Ok _ when wrong = 0 -> None
  | Ok _ -> Some "two different types are taken for one"
  | Error (Rejected { messages; _ })
    when wrong > 0
         && List.for_all (String.equal "mismatched types") messages
         && List.compare_length_with messages wrong = 0 ->
      None
  | Error (Rejected { report; _ }) -> Some report
  | Error (Raised exception_) -> Some exception_
  | Error Accepted -> failwith "a program with no Core"

let is_right { wrong_in_definition; wrong_in_main; sources = _ } =
  wrong_in_definition = 0 && wrong_in_main = 0

let mistake ({ sources; wrong_in_definition; wrong_in_main } as program) =
  List.iter (fun (name, text) -> Checked.write name text) sources;
  let rec first = function
    | [] -> if is_right program then run () else None
    | (file, wrong) :: rest -> (
        match mistake_in file ~wrong with
        | Some _ as mistake -> mistake
        | None when wrong > 0 -> None
        | None -> first rest)
  in
  first
    [
      ("lib.clm", wrong_in_definition);
      ("user.clm", 0);
      ("main.clm", wrong_in_main);
    ]

let%expect_test "a file knows what its functors make in others" =
  let check (right, wrong) seed =
    let program = program seed in
    match mistake program with
    | None when is_right program -> (right + 1, wrong)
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
        List.fold ~init:(0, 0) check (List.init 50 Fun.id))
  in
  Format.printf "%d right, %d with types that differ@." right wrong;
  [%expect {| 38 right, 12 with types that differ |}]
