(* Every way for a functor or a user of an interface to get something of a C
   header, by every kind of path:

     path             the header is
     Sealed_inside    `again::inner`, after
                        module outer { module inner : Things = h; }
                        module again = outer;
     Of_another_file  `other::own`, after `module own : Things = h;` in `other`
     Made_twice       `held::inner`, which a functor in a functor makes

   For what each C file has its own of, there has to be exactly one error. For
   the rest there has to be none. *)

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

type path = Sealed_inside | Of_another_file | Made_twice

let path_name = function
  | Sealed_inside -> "sealed inside"
  | Of_another_file -> "of another file"
  | Made_twice -> "made twice"

(* What comes before, and the path. *)
let leads_to = function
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
  | In_body
  | In_inner_body
  | As_argument
  | Behind_interface
  | In_functor_of_interface

let use_name = function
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
  String.ends_with message ~suffix:"of a C header is not supported"

let%expect_test "each thing of a header, by each path, in each use" =
  let count = ref 0 in
  let check use path thing =
    incr count;
    let is_right =
      match errors use path thing with
      | [] -> not thing.has_own_copies
      | [ message ] -> thing.has_own_copies && is_of_static message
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
        [ Sealed_inside; Of_another_file; Made_twice ])
    [
      In_body;
      In_inner_body;
      As_argument;
      Behind_interface;
      In_functor_of_interface;
    ];
  Format.printf "%d programs@." !count;
  [%expect {| 90 programs |}]
