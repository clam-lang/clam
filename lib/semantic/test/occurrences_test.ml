(* Every name of a file through [Occurrences.in_file], with its role and its
   moniker, and the summary of what each moniker stands for. *)

let shape_interface =
  {|type Point = struct { int x; int y; };
int sum(Point* p);
|}

let shape = {|int sum(Point* p) {
    return p.x + p.y;
}
|}

let main =
  {|module shape = #include "shape";

module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module int_ord {
    type Key = int;

    int compare(int a, int b) { return a - b; }
}

module cell(elem : Ord) {
    int checks = 0;

    int same(elem::Key a, elem::Key b) {
        checks++;
        return elem::compare(a, b);
    }
}

module a = cell(int_ord);
module b = cell(int_ord);

type Color = enum : int { RED, GREEN };

int area(shape::Point* p) {
    auto copy = *p;
    Color color = GREEN;
    return shape::sum(p) + copy.x + a::checks + b::checks + (color == RED);
}
|}

let files =
  [ ("shape.clmi", shape_interface); ("shape.clm", shape); ("main.clm", main) ]

(* The files on disk, in a folder of the workspace, so that the monikers have
   their paths from there. *)
let with_workspace f =
  Fs.with_temporary_directory ~prefix:"occurrences" @@ fun directory ->
  List.iter (fun (name, text) -> Fs.write Path.(directory / name) text) files;
  f directory
    (Semantic.Workspace.make
       ~header_cache:(C_headers.Cache.create ())
       ~folders:[ directory ] ~analysed:[] [])

let print_diagnostics workspace path =
  match Semantic.Workspace.analysis workspace path with
  | Ok analysis ->
      List.iter
        (fun diagnostic ->
          print_endline (Source.Diagnostic.to_string diagnostic))
        analysis.diagnostics
  | Error failure -> print_endline failure

let role_to_string : Semantic.Identity.role -> string = function
  | Defines -> "defines"
  | Declares -> "declares"
  | Uses -> "uses"

(* A moniker with its paths from [directory], as an indexer would write them
   from the root of its repository. *)
let moniker_to_string ~directory : Semantic.Moniker.t -> string = function
  | Global places ->
      let directory = Fs.canonicalize directory in
      List.map
        (fun ({ path; start } : Semantic.Identity.place) ->
          Format.asprintf "%a:%d" Path.pp
            (Path.relative_to ~directory path)
            (Source.Offset.to_int start))
        places
      |> String.concat " and "
  | Local number -> Format.asprintf "local %d" number

let print_occurrences ~directory workspace path text =
  print_diagnostics workspace path;
  List.iter
    (fun ({ span; role; moniker; defined_by; _ } : Semantic.Occurrences.t) ->
      Format.printf "%a %-8s %-8s %s%s@." Source.Span.pp span
        (Source.Span.text text span)
        (role_to_string role)
        (moniker_to_string ~directory moniker)
        (Option.fold ~none:""
           ~some:(fun by -> ", defined by " ^ moniker_to_string ~directory by)
           defined_by))
    (Semantic.Occurrences.in_file workspace path)

let%expect_test "every name of a file, with its role and its moniker" =
  with_workspace @@ fun directory workspace ->
  print_occurrences ~directory workspace Path.(directory / "main.clm") main;
  [%expect
    {|
    7..12 shape    uses     shape.clm:0
    46..49 Ord      defines  main.clm:46
    61..64 Key      defines  main.clm:61
    74..81 compare  defines  main.clm:74
    82..85 Key      uses     main.clm:61
    89..92 Key      uses     main.clm:61
    107..114 int_ord  defines  main.clm:107
    126..129 Key      defines  main.clm:126
    146..153 compare  defines  main.clm:146
    158..159 a        defines  local 0
    165..166 b        defines  local 1
    177..178 a        uses     local 0
    181..182 b        uses     local 1
    208..211 Ord      uses     main.clm:46
    223..229 checks   defines  main.clm:223
    244..248 same     defines  main.clm:244
    249..253 elem     uses     main.clm:201
    255..258 Key      uses     local 2, defined by main.clm:61
    259..260 a        defines  local 3
    262..266 elem     uses     main.clm:201
    268..271 Key      uses     local 2, defined by main.clm:61
    272..273 b        defines  local 4
    285..291 checks   uses     main.clm:223
    310..314 elem     uses     main.clm:201
    316..323 compare  uses     local 5, defined by main.clm:74
    324..325 a        uses     local 3
    327..328 b        uses     local 4
    347..348 a        defines  main.clm:347
    351..355 cell     uses     main.clm:196
    356..363 int_ord  uses     main.clm:107
    373..374 b        defines  main.clm:373
    377..381 cell     uses     main.clm:196
    382..389 int_ord  uses     main.clm:107
    398..403 Color    defines  main.clm:398
    419..422 RED      defines  main.clm:419
    424..429 GREEN    defines  main.clm:424
    438..442 area     defines  main.clm:438
    443..448 shape    uses     shape.clm:0
    450..455 Point    uses     shape.clmi:5
    457..458 p        defines  local 6
    471..475 copy     defines  local 7
    479..480 p        uses     local 6
    486..491 Color    uses     main.clm:398
    492..497 color    defines  local 8
    500..505 GREEN    uses     main.clm:424
    518..523 shape    uses     shape.clm:0
    525..528 sum      uses     shape.clm:4
    529..530 p        uses     local 6
    534..538 copy     uses     local 7
    539..540 x        uses     shape.clmi:26
    543..544 a        uses     main.clm:347
    546..552 checks   uses     main.clm:223
    555..556 b        uses     main.clm:373
    558..564 checks   uses     main.clm:223
    568..573 color    uses     local 8
    577..580 RED      uses     main.clm:419
    |}]

let%expect_test "an interface declares, and the code defines" =
  with_workspace @@ fun directory workspace ->
  print_occurrences ~directory workspace
    Path.(directory / "shape.clmi")
    shape_interface;
  print_occurrences ~directory workspace Path.(directory / "shape.clm") shape;
  [%expect
    {|
    5..10 Point    defines  shape.clmi:5
    26..27 x        defines  shape.clmi:26
    33..34 y        defines  shape.clmi:33
    43..46 sum      declares shape.clm:4
    47..52 Point    uses     shape.clmi:5
    4..7 sum      defines  shape.clm:4
    8..13 Point    uses     shape.clmi:5
    15..16 p        defines  local 0
    31..32 p        uses     local 0
    33..34 x        uses     shape.clmi:26
    37..38 p        uses     local 0
    39..40 y        uses     shape.clmi:33
    |}]

module Moniker_map = Map.Make (Semantic.Moniker)

let%expect_test "the summary of each thing that a file names" =
  with_workspace @@ fun directory workspace ->
  let path = Path.(directory / "main.clm") in
  match Semantic.Workspace.analysis workspace path with
  | Error failure -> print_endline failure
  | Ok analysis ->
      let first_names =
        List.fold_left
          (fun found ({ moniker; referent; _ } : Semantic.Occurrences.t) ->
            if Moniker_map.mem moniker found then found
            else Moniker_map.add moniker referent found)
          Moniker_map.empty
          (Semantic.Occurrences.in_file workspace path)
      in
      Moniker_map.iter
        (fun moniker referent ->
          Format.printf "%s: %s@."
            (moniker_to_string ~directory moniker)
            (Semantic.Summary.of_referent workspace analysis referent
            |> Option.value ~default:"nothing"))
        first_names;
      [%expect
        {|
        main.clm:46: module type Ord
        main.clm:61: type Key;
        main.clm:74: int compare(Key, Key)
        main.clm:107: module int_ord
        main.clm:126: type Key = int;
        main.clm:146: int compare(int, int)
        main.clm:196: module cell(elem : Ord)
        main.clm:201: module elem
        main.clm:223: int checks
        main.clm:244: int same(Key, Key)
        main.clm:347: module a
        main.clm:373: module b
        main.clm:398: type Color = enum : int;
        main.clm:419: Color RED = 0
        main.clm:424: Color GREEN = 1
        main.clm:438: int area(Point*)
        shape.clm:0: module shape
        shape.clm:4: int sum(Point*)
        shape.clmi:5: type Point = struct {
            int x;
            int y;
        };
        shape.clmi:26: int x
        local 0: int a
        local 1: int b
        local 2: type Key;
        local 3: Key a
        local 4: Key b
        local 5: int compare(Key, Key)
        local 6: Point* p
        local 7: Point copy
        local 8: Color color
        |}]

let%expect_test "the example of occurrences.mli" =
  let main =
    {|module shape = #include "shape";

int area(shape::Point* p) {
    auto copy = *p;
    return shape::sum(p) + copy.x;
}
|}
  in
  Fs.with_temporary_directory ~prefix:"occurrences" @@ fun directory ->
  List.iter
    (fun (name, text) -> Fs.write Path.(directory / name) text)
    [
      ("shape.clmi", shape_interface); ("shape.clm", shape); ("main.clm", main);
    ];
  let workspace =
    Semantic.Workspace.make
      ~header_cache:(C_headers.Cache.create ())
      ~folders:[ directory ] ~analysed:[] []
  in
  print_occurrences ~directory workspace Path.(directory / "main.clm") main;
  [%expect
    {|
    7..12 shape    uses     shape.clm:0
    38..42 area     defines  main.clm:38
    43..48 shape    uses     shape.clm:0
    50..55 Point    uses     shape.clmi:5
    57..58 p        defines  local 0
    71..75 copy     defines  local 1
    79..80 p        uses     local 0
    93..98 shape    uses     shape.clm:0
    100..103 sum      uses     shape.clm:4
    104..105 p        uses     local 0
    109..113 copy     uses     local 1
    114..115 x        uses     shape.clmi:26
    |}]

let%expect_test "two modules that only a module type defines are two locals" =
  (* `m::inner` and `n::inner` are both defined by the `inner` of `Has`, and
     are two modules, as are the `Key` in each *)
  let main =
    {|module type Any { type Key; }

module type Has { module inner : Any; }

module pair(m : Has, n : Has) {
    type First = m::inner::Key;
    type Second = n::inner::Key;
    type Again = m::inner::Key;
}
|}
  in
  Fs.with_temporary_directory ~prefix:"occurrences" @@ fun directory ->
  Fs.write Path.(directory / "main.clm") main;
  let workspace =
    Semantic.Workspace.make
      ~header_cache:(C_headers.Cache.create ())
      ~folders:[ directory ] ~analysed:[] []
  in
  print_occurrences ~directory workspace Path.(directory / "main.clm") main;
  [%expect
    {|
    12..15 Any      defines  main.clm:12
    23..26 Key      defines  main.clm:23
    43..46 Has      defines  main.clm:43
    56..61 inner    defines  main.clm:56
    64..67 Any      uses     main.clm:12
    88..91 Has      uses     main.clm:43
    97..100 Has      uses     main.clm:43
    113..118 First    defines  main.clm:113
    121..122 m        uses     main.clm:84
    124..129 inner    uses     local 0, defined by main.clm:56
    131..134 Key      uses     local 1, defined by main.clm:23
    145..151 Second   defines  main.clm:145
    154..155 n        uses     main.clm:93
    157..162 inner    uses     local 2, defined by main.clm:56
    164..167 Key      uses     local 3, defined by main.clm:23
    178..183 Again    defines  main.clm:178
    186..187 m        uses     main.clm:84
    189..194 inner    uses     local 0, defined by main.clm:56
    196..199 Key      uses     local 1, defined by main.clm:23
    |}]

(* [main] in a folder of its own, with the occurrences of it printed. *)
let print_alone main =
  Fs.with_temporary_directory ~prefix:"occurrences" @@ fun directory ->
  Fs.write Path.(directory / "main.clm") main;
  let workspace =
    Semantic.Workspace.make
      ~header_cache:(C_headers.Cache.create ())
      ~folders:[ directory ] ~analysed:[] []
  in
  print_occurrences ~directory workspace Path.(directory / "main.clm") main

let%expect_test
    "a module that the body makes from a module of a parameter is its own" =
  (* `alias` is a module of its own, which has the names of `m::inner`
     (SPEC.md, "Functors"), so it is another local. Its name declares it. *)
  print_alone
    {|module type Any { type Key; }

module type Has { module inner : Any; }

module pair(m : Has) {
    module alias = m::inner;

    type First = m::inner::Key;
    type Second = alias::Key;
}
|};
  [%expect
    {|
    12..15 Any      defines  main.clm:12
    23..26 Key      defines  main.clm:23
    43..46 Has      defines  main.clm:43
    56..61 inner    defines  main.clm:56
    64..67 Any      uses     main.clm:12
    88..91 Has      uses     main.clm:43
    106..111 alias    declares local 0, defined by main.clm:56
    114..115 m        uses     main.clm:84
    117..122 inner    uses     local 1, defined by main.clm:56
    134..139 First    defines  main.clm:134
    142..143 m        uses     main.clm:84
    145..150 inner    uses     local 1, defined by main.clm:56
    152..155 Key      uses     local 2, defined by main.clm:23
    166..172 Second   defines  main.clm:166
    175..180 alias    uses     local 0, defined by main.clm:56
    182..185 Key      uses     local 2, defined by main.clm:23
    |}]

let%expect_test "the name of a module that is another name uses that module" =
  (* `same` is `ints` by another name, so its name uses `ints` *)
  print_alone
    {|module ints {
    type Key = int;
}

module same = ints;

type Number = same::Key;
|};
  [%expect
    {|
    7..11 ints     defines  main.clm:7
    23..26 Key      defines  main.clm:23
    44..48 same     uses     main.clm:7
    51..55 ints     uses     main.clm:7
    63..69 Number   defines  main.clm:63
    72..76 same     uses     main.clm:7
    78..81 Key      uses     main.clm:23
    |}]

let%expect_test "two folders with a file of one name have two monikers" =
  Fs.with_temporary_directory ~prefix:"occurrences" @@ fun directory ->
  let text = {|int answer = 42;
|} in
  List.iter
    (fun folder ->
      Fs.make_directory Path.(directory / folder);
      Fs.write Path.(directory / folder / "x.clm") text)
    [ "a"; "b" ];
  let workspace =
    Semantic.Workspace.make
      ~header_cache:(C_headers.Cache.create ())
      ~folders:Path.[ directory / "a"; directory / "b" ]
      ~analysed:[] []
  in
  List.iter
    (fun folder ->
      print_occurrences ~directory workspace
        Path.(directory / folder / "x.clm")
        text)
    [ "a"; "b" ];
  [%expect
    {|
    4..10 answer   defines  a/x.clm:4
    4..10 answer   defines  b/x.clm:4
    |}]

let%expect_test "a member of a struct that a function declares is global" =
  (* `Pair` is a local of `first`, but its member `left` is known by its place,
     as every member is *)
  print_alone
    {|int first() {
    type Pair = struct { int left; int right; };
    Pair pair = { 1, 2 };
    return pair.left;
}
|};
  [%expect
    {|
    4..9 first    defines  main.clm:4
    23..27 Pair     defines  local 0
    43..47 left     defines  main.clm:43
    53..58 right    defines  main.clm:53
    67..71 Pair     uses     local 0
    72..76 pair     defines  local 1
    100..104 pair     uses     local 1
    105..109 left     uses     main.clm:43
    |}]
