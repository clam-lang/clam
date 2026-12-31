(* Modules that a `.clmi` declares by a module type, and that are defined as modules
   of other files, so that some are defined as themselves:

     // m0.clmi
     module sig = #include "sig";
     module s0 : sig::S;
     module o0 : sig::Outer;

     // m0.clm                              // m1.clm
     module m1 = #include "m1";             module m0 = #include "m0";

     module s0 {                            module s0 = m0::o0::inner;
         int f() { return 0; }
     }

     module outer_o0 {
         module inner = m1::s0;
         int g() { return 0; }
     }

     module o0 = outer_o0;

   The `inner` of `o0` is `m1::s0`, which is that `inner`. So there has to be an
   error for `m0.clm`, `m1.clm` and each file that calls one of the two, and none
   for a file that only calls `m0::s0`. The error is at the line that defines one
   of them: that of `module inner` in `m0.clm`, or of `module s0` in `m1.clm`. This
   is found here from how the program was made, and compared with what the compiler
   says. *)

open Choice

type kind = S | Outer

type declared = { file : int; name : string; kind : kind }
(** `s0` of `m0.clmi`, or `o0`, which stands for its `inner` here. *)

module Declared_map = Map.Make (struct
  type t = declared

  let compare = compare
end)

type definition =
  | In_braces
  | Same_as of declared  (** `module s0 = m1::s1;`, of the same kind *)
  | Through_own of declared
      (** `module own_s0 : sig::S = m1::s1;` and `module s0 = own_s0;` *)
  | Inner_in_braces of declared
      (** [module o0 { module inner = m1::s0; int g() { ... } }] *)
  | Inner_through_own of declared
      (** the same in `module outer_o0`, and `module o0 = outer_o0;` *)

let path { name; kind; file = _ } =
  match kind with S -> name | Outer -> name ^ "::inner"

let path_from_other ({ file; _ } as declared) =
  Format.asprintf "m%d::%s" file (path declared)

let is_of_kind kind declared = declared.kind = kind

let declarations random ~files =
  List.init files (fun file ->
      let some kind letter count =
        List.init count (fun index ->
            { file; name = Format.asprintf "%s%d" letter index; kind })
      in
      some S "s" (1 + below random 3) @ some Outer "o" (below random 3))
  |> List.concat

(* A module can only be defined as one of another file: in its own file, it sees
   only those above it. *)
let a_definition random ~percent_in_others all { file; kind; _ } =
  let others = List.filter (fun other -> other.file <> file) all in
  if not (happens random ~percent:percent_in_others) then In_braces
  else
    let same_kind = List.filter (is_of_kind kind) others in
    match kind with
    | S ->
        let other = one_of random others in
        if happens random ~percent:30 then Through_own other else Same_as other
    | Outer -> (
        match same_kind with
        | _ :: _ when happens random ~percent:40 ->
            Same_as (one_of random same_kind)
        | _ ->
            let other = one_of random others in
            if happens random ~percent:50 then Inner_in_braces other
            else Inner_through_own other)

type line = { text : string; defines : declared option }
(** A line of a `.clm`, and the module whose error is there if it has one. *)

let texts lines = List.map (fun text -> { text; defines = None }) lines

let in_module name lines =
  let indented line = { line with text = "    " ^ line.text } in
  texts [ Format.asprintf "module %s {" name ]
  @ List.map indented lines @ texts [ "}" ]

let function_named name =
  texts [ Format.asprintf "int %s() { return 0; }" name ]

let definition_lines declared definition =
  let { name; kind; _ } = declared in
  let bound name other =
    [
      {
        text = Format.asprintf "module %s = %s;" name other;
        defines = Some declared;
      };
    ]
  in
  let outer name other =
    in_module name (bound "inner" (path_from_other other) @ function_named "g")
  in
  match (definition, kind) with
  | In_braces, S -> in_module name (function_named "f")
  | In_braces, Outer ->
      in_module name
        (in_module "inner" (function_named "f") @ function_named "g")
  | Same_as other, S -> bound name (path_from_other other)
  | Same_as other, Outer ->
      bound name (Format.asprintf "m%d::%s" other.file other.name)
  | Through_own other, _ ->
      texts
        [
          Format.asprintf "module own_%s : sig::S = %s;" name
            (path_from_other other);
        ]
      @ bound name ("own_" ^ name)
  | Inner_in_braces other, _ -> outer name other
  | Inner_through_own other, _ ->
      outer ("outer_" ^ name) other
      @ texts [ Format.asprintf "module %s = outer_%s;" name name ]

let other_of = function
  | In_braces -> None
  | Same_as other
  | Through_own other
  | Inner_in_braces other
  | Inner_through_own other ->
      Some other

(* The circle that [declared] is on or leads into, or [] if it has code. *)
let circle_from definitions declared =
  let rec follow followed declared =
    if List.exists (( = ) declared) followed then
      let rec up_to = function
        | [] -> []
        | first :: rest ->
            if first = declared then [ first ] else first :: up_to rest
      in
      up_to followed
    else
      match other_of (Declared_map.find declared definitions) with
      | None -> []
      | Some other -> follow (declared :: followed) other
  in
  follow [] declared

let file_name file = Format.asprintf "m%d.clm" file

let includes files =
  List.map
    (fun file -> Format.asprintf {|module m%d = #include "m%d";|} file file)
    files

let text lines = String.concat "\n" lines ^ "\n"

(* Writes the `.clm` and the `.clmi`, and gives the line where each module of the
   file is defined as another. *)
let write_file definitions ~files file =
  let own =
    Declared_map.bindings definitions
    |> List.filter (fun (declared, _) -> declared.file = file)
  in
  let others = List.init files Fun.id |> List.filter (( <> ) file) in
  let lines =
    texts (includes others)
    @ List.concat_map
        (fun (declared, definition) ->
          texts [ "" ] @ definition_lines declared definition)
        own
  in
  let declaration ({ name; kind; _ }, _) =
    let module_type = match kind with S -> "S" | Outer -> "Outer" in
    Format.asprintf "module %s : sig::%s;" name module_type
  in
  Checked.write (file_name file)
    (text (List.map (fun { text; _ } -> text) lines));
  Checked.write
    (file_name file ^ "i")
    (text ({|module sig = #include "sig";|} :: List.map declaration own));
  List.mapi (fun index { defines; _ } -> (defines, index + 1)) lines
  |> List.filter_map (fun (defines, number) ->
      Option.map (fun declared -> (declared, number)) defines)

let signatures =
  {|module type S { int f(); }

module type Outer {
    module inner : S;
    int g();
}
|}

let write_main ~files called =
  let sum =
    List.map (fun declared -> path_from_other declared ^ "::f()") called
    |> String.concat " + "
  in
  Checked.write "main.clm"
    (text
       (includes (List.init files Fun.id)
       @ [ Format.asprintf "int main() { return %s; }" sum ]))

(* The message and the place of each error in [report], such as
   "module `s0` is defined as itself" and "m0.clm:3". *)
let rec errors_in = function
  | message :: at :: rest when String.starts_with ~prefix:"error: " message ->
      let place =
        match String.split_on_char ' ' at |> List.rev with
        | last :: _ -> (
            match String.split_on_char ':' last with
            | [ file; line; _ ] -> file ^ ":" ^ line
            | _ -> "no place")
        | [] -> "no place"
      in
      (message, place) :: errors_in rest
  | _ :: rest -> errors_in rest
  | [] -> []

(* The errors that can be reported for a module on a circle. If all of `o0` is
   `m1::o0`, it can be `o0` itself that is on it, and not only its `inner`. *)
let errors_of ~places declared =
  let place =
    Format.asprintf "%s:%d" (file_name declared.file)
      (Declared_map.find declared places)
  in
  List.map
    (fun name ->
      (Format.asprintf "error: module `%s` is defined as itself" name, place))
    [ path declared; declared.name ]

(* [starts] are the modules that the file has or calls. *)
let check_file definitions ~places ~seed name starts =
  let wrong what = failwith (Format.asprintf "%d, %s: %s" seed name what) in
  let allowed =
    List.concat_map (circle_from definitions) starts
    |> List.concat_map (errors_of ~places)
  in
  match (Checked.check [ name ], allowed) with
  | Accepted, [] -> 0
  | Accepted, _ :: _ -> wrong "accepted, with a module that is on a circle"
  | Raised said, _ -> wrong said
  | Rejected { report; _ }, _ ->
      let errors = errors_in (String.split_on_char '\n' report) in
      let is_allowed error = List.exists (( = ) error) allowed in
      if errors <> [] && List.for_all is_allowed errors then 1 else wrong report

type rejected = { with_modules : int; with_main : int }

let check_program seed =
  let random = Random.State.make [| seed |] in
  let files = 2 + below random 3 in
  let all = declarations random ~files in
  let percent_in_others = one_of random [ 30; 50; 80; 95 ] in
  let definitions =
    List.fold ~init:Declared_map.empty
      (fun definitions declared ->
        Declared_map.add declared
          (a_definition random ~percent_in_others all declared)
          definitions)
      all
  in
  let numbers = List.init files Fun.id in
  let places =
    List.concat_map (write_file definitions ~files) numbers
    |> Declared_map.of_list
  in
  let called = List.init (1 + below random 3) (fun _ -> one_of random all) in
  write_main ~files called;
  let check = check_file definitions ~places ~seed in
  let of_file file =
    check (file_name file) (List.filter (fun { file = f; _ } -> f = file) all)
  in
  {
    with_modules = List.map of_file numbers |> List.fold ~init:0 ( + );
    with_main = check "main.clm" called;
  }

let%expect_test "a module that is defined as itself is reported at its line" =
  let rejected =
    Checked.in_new_directory (fun () ->
        Checked.write "sig.clm" signatures;
        List.init 100 check_program)
  in
  let sum count = List.map count rejected |> List.fold ~init:0 ( + ) in
  Format.printf "%d files with modules and %d with `main` are rejected"
    (sum (fun { with_modules; _ } -> with_modules))
    (sum (fun { with_main; _ } -> with_main));
  [%expect {| 120 files with modules and 41 with `main` are rejected |}]
