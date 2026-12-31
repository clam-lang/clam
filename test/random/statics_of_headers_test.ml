(* Every way for a functor or a user of an interface to get something of a C
   header, by every kind of path:

     path             the header is
     Sealed_inside    `again::inner`, after
                        module outer { module inner : Things = h; }
                        module again = outer;
     Directly         `h`
     Of_another_file  `other::own`, after `module own : Things = h;` in `other`
     Header_there     `other::h`
     Made_twice       `held::inner`, which a functor in a functor makes

   For what each C file has its own of, there has to be exactly one error, if the
   use is in another C file. That is so for each path in a functor or behind an
   interface, and in `main` for a header that `other` includes. For the rest there
   has to be none. *)

type thing = {
  name : string;
  in_header : string;
  in_module_type : string;
  used : string -> string;  (** an expression, for the path to the module *)
  has_own_copies : bool;
}

let things =
  [
    {
      name = "variable";
      in_header = "static int thing = 5;";
      in_module_type = "int thing;";
      used = Format.asprintf "%s::thing";
      has_own_copies = true;
    };
    {
      name = "constant";
      in_header = "static const int thing = 5;";
      in_module_type = "const int thing;";
      used = Format.asprintf "%s::thing";
      has_own_copies = false;
    };
    {
      name = "extern variable";
      in_header = "extern int thing;";
      in_module_type = "int thing;";
      used = Format.asprintf "%s::thing";
      has_own_copies = false;
    };
    {
      name = "function";
      in_header = "static int thing(void) { return 1; }";
      in_module_type = "int thing();";
      used = Format.asprintf "%s::thing()";
      has_own_copies = true;
    };
    {
      name = "inline function";
      in_header = "static inline int thing(void) { return 1; }";
      in_module_type = "int thing();";
      used = Format.asprintf "%s::thing()";
      has_own_copies = false;
    };
    {
      name = "pointer to a variable";
      in_header = "static int target;\nstatic int* const thing = &target;";
      in_module_type = "int*? const thing;";
      used = Format.asprintf "(%s::thing == nullptr ? 0 : 1)";
      has_own_copies = true;
    };
  ]

type path =
  | Directly
  | Sealed_inside
  | Of_another_file
  | Header_there
  | Made_twice

let is_of_another_file = function
  | Of_another_file | Header_there -> true
  | Directly | Sealed_inside | Made_twice -> false

let path_name = function
  | Directly -> "directly"
  | Header_there -> "a header of another file"
  | Sealed_inside -> "sealed inside"
  | Of_another_file -> "of another file"
  | Made_twice -> "made twice"

(* What comes before, and the path. *)
let leads_to = function
  | Directly -> ("", "h")
  | Header_there -> ({|
module other = #include "other";
|}, "other::h")
  | Sealed_inside ->
      ( {|
module outer { module inner : Things = h; }
module again = outer;
|},
        "again::inner" )
  | Of_another_file -> ({|
module other = #include "other";
|}, "other::own")
  | Made_twice ->
      ( {|
module holds(elem : Any) { module inner = h; }
module holds_again(elem : Any) {
    module held = holds(elem);
    module inner = held::inner;
}
module held = holds_again(ints);
|},
        "held::inner" )

type use =
  | In_function
  | In_braces
  | In_body
  | In_inner_body
  | As_argument
  | Behind_interface
  | In_functor_of_interface

let is_in_same_file = function
  | In_function | In_braces -> true
  | In_body | In_inner_body | As_argument | Behind_interface
  | In_functor_of_interface ->
      false

let use_name = function
  | In_function -> "in a function"
  | In_braces -> "in a function of a module in braces"
  | In_body -> "in a body"
  | In_inner_body -> "in the body of a functor in a functor"
  | As_argument -> "as an argument"
  | Behind_interface -> "behind an interface"
  | In_functor_of_interface -> "in what a functor of the interface makes"

let module_types { in_module_type; _ } =
  Format.asprintf
    {|
module type Any { type Key; }
module type Things { %s }
module type Outer { module inner : Things; }
|}
    in_module_type

(* The interface of `main.clm`, and what is in that after the path. *)
let used use thing path =
  match use with
  | In_function ->
      (None, Format.asprintf "int get() { return (int)%s; }" (thing.used path))
  | In_braces ->
      ( None,
        Format.asprintf "module braces { int get() { return (int)%s; } }"
          (thing.used path) )
  | In_body ->
      ( None,
        Format.asprintf
          "module uses(elem : Any) { int get() { return (int)%s; } }"
          (thing.used path) )
  | In_inner_body ->
      ( None,
        Format.asprintf
          {|module uses(elem : Any) {
    module deeper(second : Any) { int get() { return (int)%s; } }
}|}
          (thing.used path) )
  | As_argument ->
      ( None,
        Format.asprintf "module takes(given : Things) {}\nmodule a = takes(%s);"
          path )
  | Behind_interface ->
      (Some "module s : Things;", Format.asprintf "module s = %s;" path)
  | In_functor_of_interface ->
      ( Some "module f(elem : Any) : Outer;",
        Format.asprintf "module f(elem : Any) { module inner = %s; }" path )

let includes_header = {|module h = #include "h.h";|}

let errors use path thing =
  Checked.in_new_directory @@ fun () ->
  let types = module_types thing in
  let before, path = leads_to path in
  let interface, after = used use thing path in
  Checked.write "h.h" (thing.in_header ^ "\n");
  Checked.write "other.clm"
    (includes_header ^ types ^ "module own : Things = h;\n");
  Option.iter
    (fun declared -> Checked.write "main.clmi" (types ^ declared ^ "\n"))
    interface;
  let types = match interface with None -> types | Some _ -> "" in
  Checked.write "main.clm"
    (String.concat "\n"
       [
         includes_header;
         types;
         "module ints { type Key = int; }";
         before;
         after;
       ]);
  match Checked.check [ "main.clm" ] with
  | Accepted -> []
  | Rejected { messages; _ } -> messages
  | Raised exception_ -> [ "raised " ^ exception_ ]

let is_of_static message =
  List.exists
    (fun suffix -> String.ends_with message ~suffix)
    [
      "of a C header is not supported";
      "of a C header through another file is not supported";
    ]

let%expect_test "each thing of a header, by each path, in each use" =
  let count = ref 0 in
  let check use path thing =
    incr count;
    let is_wrong_use =
      thing.has_own_copies
      && ((not (is_in_same_file use)) || is_of_another_file path)
    in
    let is_right =
      match errors use path thing with
      | [] -> not is_wrong_use
      | [ message ] -> is_wrong_use && is_of_static message
      | _ :: _ :: _ -> false
    in
    if not is_right then
      Format.printf "%s, %s, %s: %s@." thing.name (path_name path)
        (use_name use)
        (errors use path thing |> String.concat "; ")
  in
  List.iter
    (fun use ->
      List.iter
        (fun path -> List.iter (check use path) things)
        [ Directly; Sealed_inside; Of_another_file; Header_there; Made_twice ])
    [
      In_function;
      In_braces;
      In_body;
      In_inner_body;
      As_argument;
      Behind_interface;
      In_functor_of_interface;
    ];
  Format.printf "%d programs@." !count;
  [%expect {| 210 programs |}]

(* The same for one use, in a function of `main`, of more kinds of names and by
   more ways to the header. *)

type kind = { header : string; uses : string -> string; is_static : bool }

let kinds =
  let variable = "static int thing = 5;" in
  let function_ = "static int thing(void) { return 1; }" in
  let kind header uses ~is_static = { header; uses; is_static } in
  [
    kind variable (Format.asprintf "int got = %sthing;") ~is_static:true;
    kind variable (Format.asprintf "%sthing = 2;") ~is_static:true;
    kind variable (Format.asprintf "int* got = &%sthing;") ~is_static:true;
    kind function_ (Format.asprintf "auto got = %sthing;") ~is_static:true;
    kind "static int target = 1;\n#define thing (target + 1)"
      (Format.asprintf "int got = %sthing;")
      ~is_static:true;
    kind "static int other = 1;\n#define thing 4"
      (Format.asprintf "int got = %sthing;")
      ~is_static:false;
    kind "static int other = 1;\ntypedef struct { int x; } thing;"
      (Format.asprintf "%sthing got = { 1 };")
      ~is_static:false;
    kind "static int other = 1;\nenum color { thing, GREEN };"
      (Format.asprintf "int got = %sthing;")
      ~is_static:false;
    kind "static int other = 1;\nint thing(void);"
      (Format.asprintf "int got = %sthing();")
      ~is_static:false;
  ]

type way = {
  before : string;
  usings : string;
  prefix : string;  (** of the name *)
  of_another : bool;  (** whether the name is of another file *)
}

let own = {|module h = #include "h.h";
|}

let wrapped = {|module w = #include "wrap.h";
|}

let lib = {|module lib = #include "lib";
|}

let second = {|module second = #include "second";
|}

let between = {|module between = #include "between";
|}

let ways =
  let way ?(usings = "") before prefix ~of_another =
    { before; usings; prefix; of_another }
  in
  [
    way (own ^ lib) "h::" ~of_another:false;
    way (lib ^ own) "h::" ~of_another:false;
    way (own ^ lib) "lib::h::" ~of_another:true;
    way (lib ^ own) "lib::h::" ~of_another:true;
    way wrapped "w::" ~of_another:false;
    way (own ^ lib) "lib::w::" ~of_another:true;
    way (own ^ {|module again = #include "./h.h";|}) "again::" ~of_another:false;
    way (own ^ between) "between::lib::h::" ~of_another:true;
    way (lib ^ "module s = lib::h;") "s::" ~of_another:true;
    way own "" ~usings:"using module h;" ~of_another:false;
    way lib "" ~usings:"using module lib::h;" ~of_another:true;
    way (own ^ lib) "" ~usings:"using module h; using module lib::h;"
      ~of_another:true;
    way (lib ^ second) "h::" ~usings:"using module lib; using module second;"
      ~of_another:true;
    way (lib ^ second) "h::" ~usings:"using lib::h; using second::h;"
      ~of_another:true;
    way
      (lib ^ {|module top = #include "h.h"; module mine { module h = top; }|})
      "h::" ~usings:"using module mine; using module lib;" ~of_another:true;
    way
      (lib ^ {|module top = #include "h.h"; module mine { module h = top; }|})
      "h::" ~usings:"using module lib; using module mine;" ~of_another:true;
  ]

let verdict { header; uses; _ } { before; usings; prefix; _ } =
  Checked.in_new_directory @@ fun () ->
  Checked.write "h.h" ("#pragma once\n" ^ header ^ "\n");
  Checked.write "wrap.h" "#pragma once\n#include \"h.h\"\n";
  Checked.write "lib.clm" (own ^ wrapped);
  Checked.write "second.clm" own;
  Checked.write "between.clm" lib;
  Checked.write "main.clm"
    (Format.asprintf "%s\nmodule user {\n%s\nvoid use() { %s }\n}\n" before
       usings (uses prefix));
  Checked.check [ "main.clm" ]

let%expect_test "each kind of name of a header, by each way to it" =
  let count = ref 0 in
  let check kind way =
    incr count;
    let report messages =
      Format.printf "%s %s %s: %s@." way.before way.usings
        (kind.uses way.prefix)
        (String.concat "; " messages)
    in
    match verdict kind way with
    | Accepted -> if kind.is_static && way.of_another then report []
    | Rejected { messages = [ message ]; _ }
      when kind.is_static && way.of_another && is_of_static message ->
        ()
    | Rejected { messages; _ } -> report messages
    | Raised exception_ -> report [ "raised " ^ exception_ ]
  in
  List.iter (fun way -> List.iter (fun kind -> check kind way) kinds) ways;
  Format.printf "%d programs@." !count;
  [%expect {| 144 programs |}]
