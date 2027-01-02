module Module_id = Symbol.Module_id

let file_module name =
  let project_root = Path.of_string "/" in
  Module_id.of_file ~project_root Path.(project_root / name)

let print_diagnostics =
  List.iter (fun d -> print_endline (Source.Diagnostic.to_string d))

let parse src =
  let lexed = Lexer.run src in
  let tree, diagnostics = Parser.parse_file lexed.tokens in
  print_diagnostics (lexed.diagnostics @ diagnostics);
  Option.get (Ast.file (Cst.Node.root tree))

let elaborate elaborate_file src =
  let ({ module_; diagnostics; _ } : Modules.read) =
    elaborate_file (parse src)
  in
  print_diagnostics diagnostics;
  module_

(* Resolve [src] as the module [main]. [included] are the [.clmi] files it can
   include, by name. *)
let show ?interface ?(included = []) src =
  let loaded = ref Modules.Loaded.empty in
  let include_ (file : Modules.file) : _ Modules.included =
    let src =
      match file with
      | Module (Beside name) ->
          List.find_opt (fun (other, _) -> String.equal other name) included
      | Module (In_include_paths _) | Headers _ -> None
    in
    match src with
    | None -> Not_found
    | Some (name, src) ->
        let id = file_module name in
        let m =
          elaborate
            (Modules.of_interface id ~loaded:!loaded ~include_:(fun _ ->
                 Not_found))
            src
        in
        loaded := Modules.Loaded.add m !loaded;
        Included (Modules.File_module { module_id = id; loaded = !loaded })
  in
  let id = file_module "main" in
  let interface =
    interface
    |> Option.map
         (elaborate (Modules.of_interface id ~loaded:!loaded ~include_))
  in
  let file = parse src in
  let ({ module_ = m; diagnostics; _ } : Modules.read) =
    Modules.of_implementation id ~interface ~loaded:!loaded ~include_ file
  in
  print_diagnostics diagnostics;
  let resolved, diagnostics = Resolve.run ~loaded:!loaded m file in
  print_diagnostics diagnostics;
  Format.printf "%a" Resolve.pp resolved

let%expect_test "a name is the innermost definition of it" =
  show "int x; int f(int a) { int x = a; { int x = x; } return x; }";
  [%expect
    {|
    17 defines main:a#2
    26 defines main:x#3
    30 uses main:a#2
    39 defines main:x#4
    43 uses main:x#4
    55 uses main:x#3
    |}]

let%expect_test "a function can be used before it is declared" =
  show "int f() { return g(); } int g() { return 1; }";
  [%expect {| 17 uses main:g#1 |}]

let%expect_test "a path is the symbol of the module it leads to" =
  show
    ~included:[ ("m", "int a; int g(int x);") ]
    {|module m = #include "m"; int f() { return m::g(m::a); }|};
  [%expect {|
    42 uses m:g#1
    47 uses m:a#0
    |}]

let%expect_test "what the interface declares keeps its symbol" =
  show ~interface:"int b(); int a();"
    "int hidden() { return b(); } int a() { return hidden(); } int b() { \
     return a(); }";
  [%expect
    {|
    22 uses main:b#0
    46 uses main:hidden#2
    75 uses main:a#1
    |}]

let%expect_test "a variable of a header is in scope in both branches" =
  show "int f(int a) { if (int n = a; n) return n; else return n; }";
  [%expect
    {|
    10 defines main:a#1
    23 defines main:n#2
    27 uses main:a#1
    30 uses main:n#2
    40 uses main:n#2
    55 uses main:n#2
    |}]

let%expect_test "a name that a using brings in is the module's symbol" =
  show
    ~included:[ ("m", "int a; int g(int x);") ]
    {|module m = #include "m"; using m::g; using module m; int f() { int x = g(a); int a = x; return a; }|};
  [%expect
    {|
    67 defines main:x#1
    71 uses m:g#1
    73 uses m:a#0
    81 defines main:a#2
    85 uses main:x#1
    95 uses main:a#2
    |}]
