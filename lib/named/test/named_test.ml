(* [Named.of_names], [Named.at] and [Named.places], with the names of

     type Point = struct { int x; int y; };
     int first(Point p) { return p.x; }

   The member `x` is declared at 26..27 and used at 69..70. The parameter `p`
   is declared at 55..56 and used at 67..68. *)

let body_id =
  Symbol.Body_id.make
    (Symbol.Module_id.built_in "shape")
    (Top_level Implementation) ~start:(Source.Offset.of_int 13)
    ~name:(Some "Point")

let span start stop =
  Source.Span.make (Source.Offset.of_int start) (Source.Offset.of_int stop)

let member index : Named.referent = Member { body_id; index }

let p : Named.referent =
  Symbol (Symbol.make (Symbol.Module_id.built_in "shape") ~index:2 "p")

let x_declared =
  {
    Named.span = span 26 27;
    referent = member 0;
    site = Declares_here In_module;
    bound_in = None;
    deprecated = None;
  }

let y_declared =
  {
    Named.span = span 33 34;
    referent = member 1;
    site = Declares_here In_module;
    bound_in = None;
    deprecated = None;
  }

let x_used =
  {
    Named.span = span 69 70;
    referent = member 0;
    site = Uses_here;
    bound_in = None;
    deprecated = None;
  }

let p_declared =
  {
    Named.span = span 55 56;
    referent = p;
    site = Declares_here In_function;
    bound_in = None;
    deprecated = None;
  }

let p_used =
  {
    Named.span = span 67 68;
    referent = p;
    site = Uses_here;
    bound_in = None;
    deprecated = None;
  }

let site_name : Named.site -> string = function
  | Declares_here In_function -> "declared in a function"
  | Declares_here In_module -> "declared in a module"
  | Declares_here In_module_type -> "declared in a module type"
  | Uses_here -> "used"

let print_name offset : Named.name -> unit = function
  | { span; referent = Member { index; _ }; site; _ } ->
      Format.printf "%d: %a, the member %d, %s@." offset Source.Span.pp span
        index (site_name site)
  | { span; referent = Symbol symbol; site; _ } ->
      Format.printf "%d: %a, %a, %s@." offset Source.Span.pp span Symbol.pp
        symbol (site_name site)
  | { referent = Module _ | Functor _ | Module_type _; _ } ->
      Format.printf "%d: a module@." offset

let print_at named offset =
  match Named.at named (Source.Offset.of_int offset) with
  | [] -> Format.printf "%d: nothing@." offset
  | names -> List.iter (print_name offset) names

let print_declaration named what referent =
  match Named.places named referent with
  | [] -> Format.printf "%s is not declared here@." what
  | places ->
      List.iter
        (fun ({ span; _ } : Named.place) ->
          Format.printf "%s is declared at %a@." what Source.Span.pp span)
        places

let%expect_test "a name is found at each of its bytes, and not after it" =
  let named =
    Named.of_names
      [ x_used; p_used; y_declared; x_declared; x_used; p_declared ]
  in
  List.iter (print_at named) [ 0; 26; 27; 33; 55; 66; 67; 68; 69; 70 ];
  [%expect
    {|
    0: nothing
    26: 26..27, the member 0, declared in a module
    27: nothing
    33: 33..34, the member 1, declared in a module
    55: 55..56, p#2, declared in a function
    66: nothing
    67: 67..68, p#2, used
    68: nothing
    69: 69..70, the member 0, used
    70: nothing
    |}];
  print_declaration named "x" (member 0);
  print_declaration named "p" p;
  print_declaration named "y" (member 1);
  [%expect
    {|
    x is declared at 26..27
    p is declared at 55..56
    y is declared at 33..34
    |}]

let%expect_test "what is declared in another file is not declared here" =
  let named = Named.of_names [ x_used; p_used ] in
  print_declaration named "x" (member 0);
  print_declaration named "p" p;
  [%expect {|
    x is not declared here
    p is not declared here
    |}]

let%expect_test "two names at one offset that stand for different things" =
  (* as the name of a `using` that brings in two things, and once each where it
     is noted twice *)
  let other = { x_used with referent = member 1 } in
  print_at (Named.of_names [ x_used; other; x_used; other ]) 69;
  [%expect
    {|
    69: 69..70, the member 0, used
    69: 69..70, the member 1, used
    |}]

(* The names of

     int twice(int n);
     int twice(int n) { return n * 2; }

   where `twice` is declared at 4..9 and defined at 22..27. *)
let%expect_test "a function that is declared and then defined has two places" =
  let twice : Named.referent =
    Symbol (Symbol.make (Symbol.Module_id.built_in "shape") ~index:0 "twice")
  in
  let declares start =
    {
      Named.span = span start (start + 5);
      referent = twice;
      site = Declares_here In_module;
      bound_in = None;
      deprecated = None;
    }
  in
  print_declaration (Named.of_names [ declares 22; declares 4 ]) "twice" twice;
  [%expect
    {|
    twice is declared at 4..9
    twice is declared at 22..27
    |}]
