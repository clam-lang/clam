(* Checks of `main.clm` one after the other with one store, as the language
   server makes them: what each check reports, and which files it parsed and
   which it took from the store. *)

let options : Driver.options =
  {
    project_root = Path.here;
    include_paths = [];
    defines = [];
    header_directories = C_compiler.(header_directories clang);
    verify = false;
    constexpr_steps = Core_eval.default_steps;
    constexpr_depth = Core_eval.default_depth;
    line_directives = false;
  }

type checks = {
  header_cache : C_headers.Cache.t;
  interface_store : Interface_artifact.Store.t;
  mutable trees : (Path.t * Ast.file) list;  (** of the check before *)
}

let start () =
  {
    header_cache = C_headers.Cache.create ();
    interface_store = Interface_artifact.Store.create ();
    trees = [];
  }

(* A file whose tree is the one of the check before was not parsed again. *)
let was_kept checks (file : Driver.file) =
  List.exists
    (fun (path, tree) -> Path.equal path file.path && tree == file.tree)
    checks.trees

let analyse ~options ~root ~header_cache ~interface_store files =
  let open_files =
    Driver.Open_files.add
      (List.map (fun (name, text) -> (Path.of_string name, text)) files)
      Driver.Open_files.none
  in
  Driver.analyse ~header_cache ~interface_store options ~open_files
    (Path.of_string root)

let same_file (a : Driver.file) (b : Driver.file) =
  Path.equal a.path b.path
  && Written_value.equal
       (a.text, a.names, Lazy.force a.named)
       (b.text, b.names, Lazy.force b.named)

(* The artifact that the store has for a file is the one that a new check makes
   of it, if that keeps one. *)
let same_artifact ~store ~new_store (file : Driver.file) =
  let artifact_in store =
    Interface_artifact.Store.find store (Fs.canonicalize_file file.path)
    |> Option.map (fun ({ artifact; _ } : Interface_artifact.Store.entry) ->
        artifact)
  in
  match (artifact_in new_store, artifact_in store) with
  | None, _ -> true
  | Some _, None -> false
  | Some made, Some kept -> Written_value.equal made kept

(* Checks [root], prints what was found and which files were parsed, and then
   checks it from nothing, which must find the same. *)
let check ?(options = options) ?(root = "main.clm") checks files =
  let found =
    analyse ~options ~root ~header_cache:checks.header_cache
      ~interface_store:checks.interface_store files
  in
  let new_store = Interface_artifact.Store.create () in
  let found_anew =
    analyse ~options ~root
      ~header_cache:(C_headers.Cache.create ())
      ~interface_store:new_store files
  in
  match (found, found_anew) with
  | Error failure, _ | _, Error failure -> print_endline failure
  | Ok found, Ok anew ->
      List.iter
        (fun (diagnostic : Source.Diagnostic.t) ->
          Format.printf "%a@." Source.Diagnostic.pp diagnostic)
        found.diagnostics;
      List.rev found.files
      |> List.iter (fun (file : Driver.file) ->
          Format.printf "%a %s@." Path.pp file.path
            (if was_kept checks file then "kept" else "parsed"));
      checks.trees <-
        List.map
          (fun (file : Driver.file) -> (file.path, file.tree))
          found.files;
      if
        not
          (Written_value.equal
             (found.diagnostics, found.types, found.structs)
             (anew.diagnostics, anew.types, anew.structs)
          && List.equal same_file found.files anew.files
          && List.for_all
               (same_artifact ~store:checks.interface_store ~new_store)
               anew.files)
      then print_endline "a new check finds something else"

let point = ("point.clmi", {|type Point = struct { int x; int y; };
|})

let shape =
  ( "shape.clmi",
    {|module point = #include "point";

type Box = struct { point::Point low; point::Point high; };
|}
  )

let main =
  ( "main.clm",
    {|module shape = #include "shape";

int width(shape::Box b) {
    return b.high.x - b.low.x;
}
|}
  )

let edited_main =
  ( "main.clm",
    {|module shape = #include "shape";

int width(shape::Box b) {
    return b.high.y - b.low.y;
}
|}
  )

let%expect_test "an edit of main reads the interfaces from the store" =
  let checks = start () in
  check checks [ point; shape; main ];
  [%expect
    {|
    point.clmi parsed
    shape.clmi parsed
    main.clm parsed
    |}];
  check checks [ point; shape; edited_main ];
  [%expect
    {|
    point.clmi kept
    shape.clmi kept
    main.clm parsed
    |}]

(* No file that is parsed in the second check has the attribute. *)
let%expect_test "a deprecated name of an artifact is warned of" =
  let checks = start () in
  let old =
    ("old.clmi", {|[[deprecated("use `next`")]] int before(int n);
|})
  in
  let main body =
    ( "main.clm",
      Format.asprintf
        {|module old = #include "old";

int run(int n) {
    return %s;
}
|}
        body )
  in
  check checks [ old; main "n" ];
  [%expect {|
    old.clmi parsed
    main.clm parsed
    |}];
  check checks [ old; main "old::before(n)" ];
  [%expect
    {|
    warning 63..69: use of deprecated function `before`
    old.clmi kept
    main.clm parsed
    |}]

let%expect_test "an edit of an interface is seen by the next check" =
  let checks = start () in
  check checks [ point; shape; edited_main ];
  [%expect
    {|
    point.clmi parsed
    shape.clmi parsed
    main.clm parsed
    |}];
  let point = ("point.clmi", {|type Point = struct { int x; };
|}) in
  check checks [ point; shape; edited_main ];
  [%expect
    {|
    error 78..79: no member `y` on type `Point`
    error 88..89: no member `y` on type `Point`
    point.clmi parsed
    shape.clmi parsed
    main.clm parsed
    |}];
  check checks [ point; shape; edited_main ];
  [%expect
    {|
    error 78..79: no member `y` on type `Point`
    error 88..89: no member `y` on type `Point`
    point.clmi kept
    shape.clmi kept
    main.clm parsed
    |}]

let%expect_test "a module that was not found is looked for again" =
  let checks = start () in
  check checks [ shape; main ];
  [%expect {|
    shape.clmi parsed
    main.clm parsed
    |}];
  check checks [ point; shape; main ];
  [%expect
    {|
    point.clmi parsed
    shape.clmi parsed
    main.clm parsed
    |}]

let%expect_test "a cycle to the root is reported at each check" =
  let checks = start () in
  let cycle = ("cycle.clmi", {|module main = #include "main";
|}) in
  let main = ("main.clm", {|module cycle = #include "cycle";
|}) in
  check checks [ cycle; main ];
  [%expect
    {|
    error 15..31: cycle detected when including a module
    cycle.clmi parsed
    main.clm parsed
    |}];
  check checks [ cycle; main ];
  [%expect
    {|
    error 15..31: cycle detected when including a module
    cycle.clmi parsed
    main.clm parsed
    |}]

let%expect_test "an interface that imports C headers is kept as well" =
  let checks = start () in
  let limits =
    ( "limits.clmi",
      {|module c = #include "<stdlib.h>";

c::div_t halves(int n);
|} )
  in
  let main =
    ( "main.clm",
      {|module limits = #include "limits";

int half(int n) {
    return limits::halves(n).quot;
}
|}
    )
  in
  check checks [ limits; main ];
  [%expect {|
    limits.clmi parsed
    main.clm parsed
    |}];
  check checks [ limits; main ];
  [%expect {|
    limits.clmi kept
    main.clm parsed
    |}]

(* `strict.h` declares `first` and `both` with a `restrict`, and `plain.h`
   declares `first` without one. *)
let strict = ("strict.clmi", {|module h = #include "strict.h";
|})

let plain = ("plain.clmi", {|module h = #include "plain.h";
|})

let%expect_test
    "a function that two imports declare with another restrict is as a new \
     check has it" =
  let main =
    ( "main.clm",
      {|module strict = #include "strict";
module plain = #include "plain";

int(int*?)* from_strict = &strict::h::first;
int(int*?)* both = &strict::h::both;
|}
    )
  in
  let edited_main =
    ( "main.clm",
      {|module strict = #include "strict";
module plain = #include "plain";

int(int*?)* from_plain = &plain::h::first;
int(int*?)* both = &plain::h::both;
|}
    )
  in
  let checks = start () in
  check checks [ strict; plain; main ];
  [%expect
    {|
    error 133..149: mismatched types
    strict.clmi parsed
    plain.clmi parsed
    main.clm parsed
    |}];
  check checks [ strict; plain; edited_main ];
  [%expect
    {|
    error 131..146: mismatched types
    strict.clmi kept
    plain.clmi kept
    main.clm parsed
    |}];
  check (start ()) [ strict; plain; edited_main ];
  [%expect
    {|
    error 131..146: mismatched types
    strict.clmi parsed
    plain.clmi parsed
    main.clm parsed
    |}]

let%expect_test
    "an interface is kept when an import that it does not reach drops a \
     restrict" =
  let checked =
    ( "checked.clmi",
      {|module strict = #include "strict";

module type Plain { int first(int*? out); }

module loose : Plain = strict::h;
|}
    )
  in
  let main =
    ( "main.clm",
      {|module strict = #include "strict";
module checked = #include "checked";
|}
    )
  in
  let with_plain =
    ( "main.clm",
      {|module strict = #include "strict";
module plain = #include "plain";
module checked = #include "checked";
|}
    )
  in
  let checks = start () in
  check checks [ strict; plain; checked; main ];
  [%expect
    {|
    strict.clmi parsed
    checked.clmi parsed
    main.clm parsed
    |}];
  check checks [ strict; plain; checked; with_plain ];
  [%expect
    {|
    strict.clmi kept
    plain.clmi parsed
    checked.clmi kept
    main.clm parsed
    |}];
  check checks [ strict; plain; checked; with_plain ];
  [%expect
    {|
    strict.clmi kept
    plain.clmi kept
    checked.clmi kept
    main.clm parsed
    |}]

let%expect_test "a module gets a .clmi with the text of its .clm" =
  let text = {|type Point = struct { int x; int y; };
|} in
  let user =
    ( "user.clmi",
      {|module geo = #include "geo";

type Box = struct { geo::Point low; };
|}
    )
  in
  let main =
    ( "main.clm",
      {|module user = #include "user";
module geo = #include "geo";

int f(user::Box b, geo::Point p) {
    b.low = p;
    return b.low.x;
}
|}
    )
  in
  let checks = start () in
  check checks [ ("geo.clm", text); user; main ];
  [%expect
    {|
    geo.clm parsed
    user.clmi parsed
    main.clm parsed
    |}];
  check checks [ ("geo.clm", text); ("geo.clmi", text); user; main ];
  [%expect
    {|
    geo.clmi parsed
    user.clmi parsed
    main.clm parsed
    |}];
  check checks [ ("geo.clm", text); user; main ];
  [%expect
    {|
    geo.clm parsed
    user.clmi parsed
    main.clm parsed
    |}]

let%expect_test
    "an include that is not followed does not count when a sibling reads the \
     module" =
  let odd =
    ( "odd.clmi",
      {|module type Any { type Key; }

module holds(elem : Any) {
    module point = #include "point";
}
|}
    )
  in
  let sibling = ("sibling.clmi", {|module point = #include "point";
|}) in
  let with_sibling =
    ( "main.clm",
      {|module sibling = #include "sibling";
module odd = #include "odd";
|} )
  in
  let without = ("main.clm", {|module odd = #include "odd";
|}) in
  let checks = start () in
  check checks [ point; odd; sibling; with_sibling ];
  [%expect
    {|
    point.clmi parsed
    sibling.clmi parsed
    odd.clmi parsed
    main.clm parsed
    |}];
  check checks [ point; odd; sibling; without ];
  [%expect {|
    odd.clmi kept
    main.clm parsed
    |}];
  check checks [ point; odd; sibling; with_sibling ];
  [%expect
    {|
    point.clmi parsed
    sibling.clmi parsed
    odd.clmi kept
    main.clm parsed
    |}]

(* `partial.h` declares what `whole.h` does too, and gives `struct pair` no
   body. *)
let%expect_test "an import is another one after the import of a sibling" =
  let whole = ("whole.clmi", {|module h = #include "whole.h";
|}) in
  let partial =
    ( "partial.clmi",
      {|module h = #include "partial.h";

type Holder = struct { h::pair* p; };

int(int*?)* function = &h::shared;
|}
    )
  in
  let alone = ("main.clm", {|module partial = #include "partial";
|}) in
  let after =
    ( "main.clm",
      {|module whole = #include "whole";
module partial = #include "partial";
|}
    )
  in
  let before =
    ( "main.clm",
      {|module partial = #include "partial";
module whole = #include "whole";
|}
    )
  in
  let checks = start () in
  check checks [ whole; partial; alone ];
  [%expect {|
    partial.clmi parsed
    main.clm parsed
    |}];
  check checks [ whole; partial; after ];
  [%expect
    {|
    whole.clmi parsed
    partial.clmi parsed
    main.clm parsed
    |}];
  check checks [ whole; partial; before ];
  [%expect
    {|
    partial.clmi parsed
    whole.clmi parsed
    main.clm parsed
    |}]

let%expect_test "a cycle below the root is found from either side" =
  let x = ("x.clmi", {|module y = #include "y";

type X = int;
|}) in
  let y = ("y.clmi", {|module x = #include "x";

type Y = int;
|}) in
  let without_cycle = ("y.clmi", {|type Y = int;
|}) in
  let from_x =
    ("main.clm", {|module x = #include "x";
module y = #include "y";
|})
  in
  let from_y =
    ("main.clm", {|module y = #include "y";
module x = #include "x";
|})
  in
  let checks = start () in
  check checks [ x; y; from_x ];
  [%expect {|
    y.clmi parsed
    x.clmi parsed
    main.clm parsed
    |}];
  check checks [ x; y; from_y ];
  [%expect {|
    x.clmi parsed
    y.clmi parsed
    main.clm parsed
    |}];
  check checks [ x; without_cycle; from_x ];
  [%expect {|
    y.clmi parsed
    x.clmi parsed
    main.clm parsed
    |}];
  check checks [ x; y; from_y ];
  [%expect {|
    x.clmi parsed
    y.clmi parsed
    main.clm parsed
    |}]

(* `shape` is kept while `main.clmi` ends the cycle. Without it, the look at the
   artifact of `shape` finds the cycle to the root, which is reported once. *)
let%expect_test "a cycle that the look at an artifact finds is reported" =
  let shape =
    ( "shape.clmi",
      {|module point = #include "point";
module main = #include "main";

type Box = struct { point::Point low; };
|}
    )
  in
  let interface = ("main.clmi", {|type Id = int;
|}) in
  let main = ("main.clm", {|module shape = #include "shape";
|}) in
  let checks = start () in
  check checks [ point; shape; interface; main ];
  [%expect
    {|
    main.clmi parsed
    point.clmi parsed
    shape.clmi parsed
    main.clm parsed
    |}];
  check ~root:"shape.clmi" checks [ point; shape; interface; main ];
  [%expect {|
    point.clmi kept
    main.clmi kept
    shape.clmi kept
    |}];
  check checks [ point; shape; main ];
  [%expect
    {|
    error 15..31: cycle detected when including a module
    point.clmi kept
    shape.clmi parsed
    main.clm parsed
    |}]

let%expect_test "a header that changes on disk is seen by the next check" =
  let uses = ("uses.clmi", {|module h = #include "edited.h";

h::T value;
|}) in
  let main =
    ( "main.clm",
      {|module uses = #include "uses";

int f() {
    return uses::value.x;
}
|}
    )
  in
  let header = Path.of_string "edited.h" in
  let checks = start () in
  Fs.write header {|typedef struct { int x; } T;
|};
  check checks [ uses; main ];
  [%expect {|
    uses.clmi parsed
    main.clm parsed
    |}];
  check checks [ uses; main ];
  [%expect {|
    uses.clmi kept
    main.clm parsed
    |}];
  Fs.write header {|typedef struct { int other; } T;
|};
  check checks [ uses; main ];
  [%expect
    {|
    error 65..66: no member `x` on type `T`
    uses.clmi parsed
    main.clm parsed
    |}];
  Fs.remove header;
  check checks [ uses; main ];
  [%expect {|
    uses.clmi parsed
    main.clm parsed
    |}]

(* The artifact of `mid.clmi` names the header only by its file, and has to be
   made again all the same. *)
let%expect_test "a header that changes is seen through two files" =
  let low = ("low.clmi", {|module h = #include "through.h";
|}) in
  let mid =
    ( "mid.clmi",
      {|module low = #include "low";

module again = low::h;

again::T value;
|}
    )
  in
  let main =
    ( "main.clm",
      {|module mid = #include "mid";

int f() {
    return mid::value.x;
}
|} )
  in
  let header = Path.of_string "through.h" in
  let checks = start () in
  Fs.write header {|typedef struct { int x; } T;
|};
  check checks [ low; mid; main ];
  [%expect
    {|
    low.clmi parsed
    mid.clmi parsed
    main.clm parsed
    |}];
  check checks [ low; mid; main ];
  [%expect {|
    low.clmi kept
    mid.clmi kept
    main.clm parsed
    |}];
  Fs.write header {|typedef struct { int other; } T;
|};
  check checks [ low; mid; main ];
  [%expect
    {|
    error 62..63: no member `x` on type `T`
    low.clmi parsed
    mid.clmi parsed
    main.clm parsed
    |}];
  Fs.remove header

(* Each C file has its own copy of `counter`. Whose it is has to be known also
   when `lib.clmi` comes from the store, which has no names of the header. *)
let%expect_test "a `static` variable belongs to a file that was kept" =
  let lib = ("lib.clmi", {|module h = #include "static.h";
|}) in
  let main =
    ( "main.clm",
      {|module h = #include "static.h";
module lib = #include "lib";

int own() {
    return h::counter;
}

int other() {
    return lib::h::counter;
}
|}
    )
  in
  let header = Path.of_string "static.h" in
  let checks = start () in
  Fs.write header {|static int counter = 0;
|};
  check checks [ lib; main ];
  [%expect
    {|
    error 125..140: using a `static` variable of a C header through another file is not supported
    lib.clmi parsed
    main.clm parsed
    |}];
  check checks [ lib; main ];
  [%expect
    {|
    error 125..140: using a `static` variable of a C header through another file is not supported
    lib.clmi kept
    main.clm parsed
    |}];
  Fs.remove header

let artifact_of checks name : Interface_artifact.t =
  match
    Interface_artifact.Store.find checks.interface_store
      (Fs.canonicalize_file (Path.of_string name))
  with
  | Some { artifact; _ } -> artifact
  | None -> failwith "not kept"

(* An artifact is to be written to a file, so it has no function and no lazy
   value in it. *)
let%expect_test "an artifact can be marshalled" =
  let holds =
    ( "holds.clmi",
      {|module c = #include "<stdlib.h>";

module type Any { type Key; }

module holds(elem : Any) : { type Box = struct { elem::Key key; }; };

module ints { type Key = int; }

module a = holds(ints);

c::div_t halves(int n);
|}
    )
  in
  let main = ("main.clm", {|module holds = #include "holds";
|}) in
  let checks = start () in
  check checks [ holds; main ];
  [%expect {|
    holds.clmi parsed
    main.clm parsed
    |}];
  let written = Marshal.to_string (artifact_of checks "holds.clmi") [] in
  let read : Interface_artifact.t = Marshal.from_string written 0 in
  print_endline
    (if String.equal (Marshal.to_string read []) written then "the same"
     else "another");
  [%expect {| the same |}]

(* A file with no `.clmi`, which is then what others see of the module. Its
   types and constants call its own functions. *)
let rows_of body =
  ( "rows.clm",
    Format.asprintf
      {|constexpr int rows(int n) { return %s; }

constexpr int ROWS = rows(8);
type Column = int[rows(8)];
|}
      body )

(* It is wrong if `ROWS` is less than 4, or if `Column` is not an `int[4]`. *)
let uses_rows =
  ( "main.clm",
    {|module rows = #include "rows";

int[rows::ROWS] numbers = { 1, 2, 3, 4 };

int last(rows::Column* column) {
    int[4]* four = column;
    return (*four)[3];
}
|}
  )

let%expect_test "a length that calls a constexpr function is kept" =
  let checks = start () in
  check checks [ rows_of "n / 2"; uses_rows ];
  [%expect {|
    rows.clm parsed
    main.clm parsed
    |}];
  check checks [ rows_of "n / 2"; uses_rows ];
  [%expect {|
    rows.clm kept
    main.clm parsed
    |}]

let%expect_test
    "an edit of the body of a constexpr function changes the length that \
     others see" =
  let checks = start () in
  check checks [ rows_of "n / 2"; uses_rows ];
  [%expect {|
    rows.clm parsed
    main.clm parsed
    |}];
  check checks [ rows_of "n / 4"; uses_rows ];
  [%expect
    {|
    error 66..67: too many values for `int[2]`
    error 127..133: mismatched types
    rows.clm parsed
    main.clm parsed
    |}];
  check checks [ rows_of "n / 2"; uses_rows ];
  [%expect {|
    rows.clm parsed
    main.clm parsed
    |}]

(* With one step for each constant, `rows(8)` has no value, which is reported in
   `rows.clm`. `main.clm` has too many numbers once it has one. *)
let%expect_test "another limit for constexpr functions reads the file again" =
  let main =
    ( "main.clm",
      {|module rows = #include "rows";

int[rows::ROWS] numbers = { 1, 2, 3, 4, 5 };
|}
    )
  in
  let files = [ rows_of "n == 0 ? 4 : rows(n - 1)"; main ] in
  let low_steps = { options with constexpr_steps = 1 } in
  let low_depth = { options with constexpr_depth = 2 } in
  let checks = start () in
  check ~options:low_steps checks files;
  [%expect {|
    rows.clm parsed
    main.clm parsed
    |}];
  check checks files;
  [%expect
    {|
    error 72..73: too many values for `int[4]`
    rows.clm parsed
    main.clm parsed
    |}];
  check ~options:low_depth checks files;
  [%expect {|
    rows.clm parsed
    main.clm parsed
    |}];
  check checks files;
  [%expect
    {|
    error 72..73: too many values for `int[4]`
    rows.clm parsed
    main.clm parsed
    |}]

let bad text = ("bad.clm", text)

(* `main.clm` has too many numbers if it knows `ROWS`, which `bad.clm` has
   nothing to do with. *)
let uses_rows_after_bad =
  ( "main.clm",
    {|module bad = #include "bad";
module rows = #include "rows";

int[rows::ROWS] numbers = { 1, 2, 3, 4, 5 };
|}
  )

let%expect_test
    "an error of a sibling does not stop the calls of a constexpr function" =
  let checks = start () in
  let with_error = bad {|type Bad = struct { int[0] none; };
|} in
  let without = bad {|type Bad = struct { int[1] one; };
|} in
  check checks [ with_error; rows_of "n / 2"; uses_rows_after_bad ];
  [%expect
    {|
    error 101..102: too many values for `int[4]`
    bad.clm parsed
    rows.clm parsed
    main.clm parsed
    |}];
  check checks [ without; rows_of "n / 2"; uses_rows_after_bad ];
  [%expect
    {|
    error 101..102: too many values for `int[4]`
    bad.clm parsed
    rows.clm kept
    main.clm parsed
    |}]

(* `calls.clm` reaches the mistake, so its own calls do not run either. *)
let%expect_test
    "a file calls its constexpr functions again once what it includes is right"
    =
  let calls_own =
    ( "calls.clm",
      {|module bad = #include "bad";

constexpr int two() { return 2; }
constexpr int TWO = two();
|}
    )
  in
  let main =
    ( "main.clm",
      {|module calls = #include "calls";

int[calls::TWO] numbers = { 1, 2, 3 };
|}
    )
  in
  let checks = start () in
  check checks [ bad {|type Bad = struct { int[0] none; };
|}; calls_own; main ];
  [%expect
    {|
    bad.clm parsed
    calls.clm parsed
    main.clm parsed
    |}];
  check checks [ bad {|type Bad = struct { int[1] one; };
|}; calls_own; main ];
  [%expect
    {|
    error 68..69: too many values for `int[2]`
    bad.clm parsed
    calls.clm parsed
    main.clm parsed
    |}]

(* The functors of a module are checked when its code is needed for an
   application. That is here the code of `cells`, with the functions that the
   artifact has after it was written and read. *)
let%expect_test "a functor calls the constexpr functions of an artifact" =
  let text =
    {|constexpr int width(int n) { return 2 * n; }

int[width(1)] pair = {};

module type Any { type Key; }

module cells(elem : Any) {
    int eight = width(4);
}
|}
  in
  let main =
    ( "main.clm",
      {|module cells = #include "cells";

module ints { type Key = int; }

module a = cells::cells(ints);

int get() { return a::eight; }
|}
    )
  in
  let checks = start () in
  check checks [ ("cells.clm", text); main ];
  [%expect {|
    cells.clm parsed
    main.clm parsed
    |}];
  check checks [ ("cells.clm", text); main ];
  [%expect {|
    cells.clm kept
    main.clm parsed
    |}];
  let { Interface_artifact.contents = { names; types; constexpr; _ }; _ } =
    Marshal.from_string
      (Marshal.to_string (artifact_of checks "cells.clm") [])
      0
  in
  let tree =
    List.find_map
      (fun (path, tree) ->
        if Path.equal path (Path.of_string "cells.clm") then Some tree else None)
      checks.trees
    |> Option.get
  in
  let resolved, _ =
    Resolve.functors ~loaded:Modules.Loaded.empty names tree
      ~after:constexpr.uses
  in
  let { Check.typed; diagnostics; constants = _ } =
    Check.functors_of Target.host ~loaded:Modules.Loaded.empty names ~resolved
      ~interface:types ~real:None ~constexpr:constexpr.checked
      ~of_modules:(fun _ -> failwith "the file includes nothing")
      { path = Path.of_string "cells.clm"; text }
      tree
  in
  List.iter (Format.printf "%a@." Source.Diagnostic.pp) diagnostics;
  typed.functors
  |> List.iter (fun ({ variables; _ } : Typed.functor_) ->
      variables
      |> List.iter (fun ({ symbol; value; _ } : Typed.variable) ->
          match value with
          | Int_value { value; _ } ->
              Format.printf "%a = %a@." Symbol.pp symbol Z.pp_print value
          | _ -> print_endline "another value"));
  [%expect {| eight#5 = 8 |}]

let%expect_test
    "an error comes and goes in one of two modules that include the same one" =
  let checks = start () in
  let bad_with = ("bad.clm", "type Bad = struct { int[0] none; };\n") in
  let bad_without = ("bad.clm", "type Bad = struct { int[1] one; };\n") in
  let a =
    ( "a.clm",
      {|module bad = #include "bad";
module rows = #include "rows";
constexpr int a() { return rows::ROWS + 1; }
constexpr int A = a();
int[a()] cells = {};
|}
    )
  in
  let b =
    ( "b.clm",
      {|module rows = #include "rows";
constexpr int b() { return rows::ROWS + 2; }
constexpr int B = b();
int[b()] cells = {};
|}
    )
  in
  let main first second =
    ( "main.clm",
      Format.asprintf
        {|module %s = #include "%s";
module %s = #include "%s";
int[a::A] x = { 1, 2, 3, 4, 5, 6 };
int[b::B] y = { 1, 2, 3, 4, 5, 6, 7 };
|}
        first first second second )
  in
  let run bad rows m = check checks [ bad; rows_of rows; a; b; m ] in
  run bad_with "n / 2" (main "a" "b");
  run bad_without "n / 2" (main "a" "b");
  run bad_without "n / 2" (main "b" "a");
  run bad_with "n / 2" (main "b" "a");
  run bad_with "n / 4" (main "b" "a");
  run bad_without "n / 4" (main "a" "b");
  run bad_without "n / 0" (main "a" "b");
  run bad_without "n / 2" (main "a" "b");
  [%expect
    {|
    error 120..121: too many values for `int[6]`
    bad.clm parsed
    rows.clm parsed
    a.clm parsed
    b.clm parsed
    main.clm parsed
    error 81..82: too many values for `int[5]`
    error 120..121: too many values for `int[6]`
    bad.clm parsed
    rows.clm kept
    a.clm parsed
    b.clm kept
    main.clm parsed
    error 81..82: too many values for `int[5]`
    error 120..121: too many values for `int[6]`
    rows.clm kept
    b.clm kept
    bad.clm kept
    a.clm kept
    main.clm parsed
    error 120..121: too many values for `int[6]`
    rows.clm kept
    b.clm kept
    bad.clm parsed
    a.clm parsed
    main.clm parsed
    error 114..115: too many values for `int[4]`
    rows.clm parsed
    b.clm parsed
    bad.clm kept
    a.clm parsed
    main.clm parsed
    error 75..76: too many values for `int[3]`
    error 114..115: too many values for `int[4]`
    bad.clm parsed
    rows.clm kept
    a.clm parsed
    b.clm kept
    main.clm parsed
    bad.clm kept
    rows.clm parsed
    a.clm parsed
    b.clm parsed
    main.clm parsed
    error 81..82: too many values for `int[5]`
    error 120..121: too many values for `int[6]`
    bad.clm kept
    rows.clm parsed
    a.clm parsed
    b.clm parsed
    main.clm parsed
    |}]

let%expect_test "a cycle of includes comes and goes" =
  let checks = start () in
  let calls back =
    ( "calls.clm",
      Format.asprintf
        {|%s
constexpr int two() { return 2; }
constexpr int TWO = two();
int[two()] pair = {};
|}
        (if back then {|module back = #include "back";|} else "") )
  in
  let back =
    ( "back.clm",
      {|module calls = #include "calls";
constexpr int three() { return calls::TWO + 1; }
constexpr int THREE = three();
|}
    )
  in
  let main =
    ( "main.clm",
      {|module calls = #include "calls";
module back = #include "back";
int[calls::TWO] numbers = { 1, 2, 3 };
int[back::THREE] more = { 1, 2, 3, 4 };
|}
    )
  in
  let main2 =
    ( "main.clm",
      {|module back = #include "back";
module calls = #include "calls";
int[calls::TWO] numbers = { 1, 2, 3 };
int[back::THREE] more = { 1, 2, 3, 4 };
|}
    )
  in
  check checks [ calls true; back; main ];
  check checks [ calls false; back; main ];
  check checks [ calls true; back; main ];
  check checks [ calls true; back; main2 ];
  check checks [ calls false; back; main2 ];
  check checks [ calls false; back; main ];
  check ~root:"back.clm" checks [ calls false; back; main ];
  check ~root:"back.clm" checks [ calls true; back; main ];
  check ~root:"calls.clm" checks [ calls true; back; main ];
  check ~root:"calls.clm" checks [ calls false; back; main ];
  check checks [ calls false; back; main ];
  [%expect
    {|
    back.clm parsed
    calls.clm parsed
    main.clm parsed
    error 98..99: too many values for `int[2]`
    error 138..139: too many values for `int[3]`
    calls.clm parsed
    back.clm parsed
    main.clm parsed
    back.clm parsed
    calls.clm parsed
    main.clm parsed
    calls.clm parsed
    back.clm parsed
    main.clm parsed
    error 98..99: too many values for `int[2]`
    error 138..139: too many values for `int[3]`
    calls.clm parsed
    back.clm parsed
    main.clm parsed
    error 98..99: too many values for `int[2]`
    error 138..139: too many values for `int[3]`
    calls.clm kept
    back.clm kept
    main.clm parsed
    calls.clm kept
    back.clm parsed
    error 15..31: cycle detected when including a module
    calls.clm parsed
    back.clm parsed
    error 14..29: cycle detected when including a module
    back.clm parsed
    calls.clm parsed
    calls.clm parsed
    error 98..99: too many values for `int[2]`
    error 138..139: too many values for `int[3]`
    calls.clm parsed
    back.clm parsed
    main.clm parsed
    |}]

let%expect_test "the module that is checked changes" =
  let checks = start () in
  let lib ok =
    ( "lib.clm",
      Format.asprintf
        {|constexpr int two() { return 2; }
constexpr int TWO = two();
int plain() { return %s; }
constexpr int broken() { return %s; }
|}
        (if ok then "1" else "missing")
        (if ok then "1" else "\"text\"") )
  in
  let main =
    ( "main.clm",
      {|module lib = #include "lib";
int[lib::TWO] numbers = { 1, 2, 3 };
|} )
  in
  check checks [ lib false; main ];
  check ~root:"lib.clm" checks [ lib false; main ];
  check checks [ lib false; main ];
  check checks [ lib true; main ];
  check ~root:"lib.clm" checks [ lib true; main ];
  check checks [ lib true; main ];
  [%expect
    {|
    error 61..62: too many values for `int[2]`
    lib.clm parsed
    main.clm parsed
    error 82..89: cannot find `missing` in this scope
    error 125..131: mismatched types
    lib.clm parsed
    error 61..62: too many values for `int[2]`
    lib.clm parsed
    main.clm parsed
    error 61..62: too many values for `int[2]`
    lib.clm parsed
    main.clm parsed
    lib.clm parsed
    error 61..62: too many values for `int[2]`
    lib.clm parsed
    main.clm parsed
    |}]

let%expect_test "a functor behind an interface calls a constexpr function" =
  let checks = start () in
  let clmi =
    ( "cells.clmi",
      {|module type Any { type Key; }

module type Cells {
    int eight;

    int count();
}

module cells(elem : Any) : Cells;

type Row = struct { int[4] cells; };
|}
    )
  in
  let clm n =
    ( "cells.clm",
      Format.asprintf
        {|constexpr int width(int n) { return %s * n; }
int[width(1)] pair = {};
module cells(elem : Any) {
    int eight = width(4);
    int[width(2)] more = {};
    int count() {
        switch (eight) {
            case width(4):
                return 1;
            default: return 0;
        }
    }
}
|}
        n )
  in
  let main =
    ( "main.clm",
      {|module cells = #include "cells";
module ints { type Key = int; }
module a = cells::cells(ints);
int get() { return a::eight; }
|}
    )
  in
  check checks [ clmi; clm "2"; main ];
  check checks [ clmi; clm "2"; main ];
  check checks [ clmi; clm "0"; main ];
  check checks [ clmi; clm "\"s\""; main ];
  check checks [ clmi; clm "2"; main ];
  check ~root:"cells.clm" checks [ clmi; clm "2"; main ];
  check ~root:"cells.clm" checks [ clmi; clm "0"; main ];
  check checks [ clmi; clm "0"; main ];
  [%expect
    {|
    cells.clmi parsed
    main.clm parsed
    cells.clmi kept
    main.clm parsed
    cells.clmi kept
    main.clm parsed
    cells.clmi kept
    main.clm parsed
    cells.clmi kept
    main.clm parsed
    cells.clmi kept
    cells.clm parsed
    error 49..57: array length is not greater than zero
    error 131..139: array length is not greater than zero
    cells.clmi kept
    cells.clm parsed
    cells.clmi kept
    main.clm parsed
    |}]

let%expect_test "errors stay in the order of the file with other limits" =
  let checks = start () in
  let lib =
    ( "lib.clm",
      {|type Late = int[late(0)];
constexpr int deep(int n) { return n == 0 ? 1 : deep(n - 1) + 1; }
int[deep(600)] a = {};
constexpr int D = deep(30);
type E = enum { A = deep(3), B = late(1) };
constexpr int late(int n) { return 10 / n; }
constexpr int count_up(int n) {
    int total = 0;
    for (int i = 0; i < n; i++) {
        total += 1;
    }
    return total;
}
int[count_up(100000)] big = {};
|}
    )
  in
  let main =
    ("main.clm", {|module lib = #include "lib";
int[lib::D] numbers = { 1 };
|})
  in
  let low = { options with constexpr_steps = 100 } in
  let shallow = { options with constexpr_depth = 10 } in
  check checks [ lib; main ];
  check ~options:low checks [ lib; main ];
  check ~options:shallow checks [ lib; main ];
  check checks [ lib; main ];
  check checks [ lib; main ];
  [%expect
    {|
    error 51..56: missing elements in initializer of `int[31]`
    lib.clm parsed
    main.clm parsed
    lib.clm parsed
    main.clm parsed
    lib.clm parsed
    main.clm parsed
    error 51..56: missing elements in initializer of `int[31]`
    lib.clm parsed
    main.clm parsed
    error 51..56: missing elements in initializer of `int[31]`
    lib.clm kept
    main.clm parsed
    |}]

let%expect_test "a length follows the members of a struct that a call uses" =
  let checks = start () in
  let rows cells =
    ( "rows.clmi",
      Format.asprintf
        {|type Row = struct { int[%s] cells; Row*? next; };
int sum(Row* row);
|}
        cells )
  in
  let clm =
    ( "rows.clm",
      {|int[width()] numbers = { 1, 2, 3 };
constexpr int width() {
    Row row = {};
    return (int)row.cells[..].len;
}
int sum(Row* row) { return row.cells[0] + numbers[0]; }
|}
    )
  in
  let lib member =
    ( "lib.clm",
      Format.asprintf
        {|type Table = struct { int[width()] cells; };
constexpr int width() {
    Pair pair = {};
    return (int)pair.both[..].len + 1;
}
type Pair = struct { %s both; };
constexpr int WIDTH = width();
|}
        member )
  in
  let main =
    ( "main.clm",
      {|module rows = #include "rows";
module lib = #include "lib";
lib::Table table = { { 1, 2, 3 } };
int[lib::WIDTH] numbers = { 1, 2, 3 };
|}
    )
  in
  check ~root:"rows.clm" checks [ rows "3"; clm; lib "int[2]"; main ];
  check ~root:"rows.clm" checks [ rows "2"; clm; lib "int[2]"; main ];
  check checks [ rows "2"; clm; lib "int[2]"; main ];
  check checks [ rows "2"; clm; lib "int[2]"; main ];
  check checks [ rows "2"; clm; lib "int[1]"; main ];
  check checks [ rows "2"; clm; lib "int[width()]"; main ];
  check ~root:"lib.clm" checks [ lib "int[width()]" ];
  check checks [ rows "2"; clm; lib "int[2]"; main ];
  [%expect
    {|
    rows.clmi parsed
    rows.clm parsed
    error 31..32: too many values for `int[2]`
    rows.clmi parsed
    rows.clm parsed
    rows.clmi kept
    lib.clm parsed
    main.clm parsed
    rows.clmi kept
    lib.clm kept
    main.clm parsed
    error 89..90: too many values for `int[2]`
    error 130..131: too many values for `int[2]`
    rows.clmi kept
    lib.clm parsed
    main.clm parsed
    rows.clmi kept
    lib.clm parsed
    main.clm parsed
    error 155..162: cycle detected when checking `width`
    lib.clm parsed
    rows.clmi parsed
    lib.clm parsed
    main.clm parsed
    |}]

let%expect_test
    "a call in a type uses a struct of another file, which is broken and \
     repaired" =
  let checks = start () in
  let shapes member =
    ( "shapes.clm",
      Format.asprintf
        {|type Shape = struct { %s sides; Shape*? next; };
type Pair = struct { Shape a; Shape b; };
|}
        member )
  in
  let hidden member =
    ( "hidden.clmi",
      Format.asprintf {|type Key;
type Cell = struct { %s more; Key*? key; };
|}
        member )
  in
  let hidden_clm =
    ( "hidden.clm",
      {|type Key = Cell;
int[own()] cells = { 1, 2 };
constexpr int own() {
    Cell cell = {};
    return (int)cell.more[..].len;
}
|}
    )
  in
  let main =
    ( "main.clm",
      {|module shapes = #include "shapes";
module hidden = #include "hidden";
int[sides()] of_shape = { 1, 2 };
constexpr int sides() {
    shapes::Pair pair = {};
    return (int)pair.b.sides[..].len;
}
int[more()] of_cell = { 1, 2 };
constexpr int more() {
    hidden::Cell cell = {};
    return (int)cell.more[..].len;
}
|}
    )
  in
  let two = "int[2]" in
  let all ?(shape = two) ?(cell = two) () =
    [ shapes shape; hidden cell; hidden_clm; main ]
  in
  check checks (all ());
  print_endline "-- the struct of an included file";
  check checks (all ~shape:"int[1]" ());
  check checks (all ~shape:"int[0]" ());
  check checks (all ~shape:"int*[2]" ());
  check checks (all ~shape:"Pair" ());
  check checks (all ());
  print_endline "-- the struct of an interface";
  check checks (all ~cell:"int[1]" ());
  check checks (all ~cell:"int[0]" ());
  check checks (all ~cell:"Missing" ());
  check checks (all ());
  print_endline "-- seen from the module of the interface";
  check ~root:"hidden.clm" checks (all ());
  check ~root:"hidden.clm" checks (all ~cell:"int[1]" ());
  check ~root:"hidden.clm" checks (all ~cell:"Cell" ());
  check ~root:"hidden.clm" checks (all ~cell:"Key[2]" ());
  check ~root:"hidden.clm" checks (all ());
  [%expect
    {|
    shapes.clm parsed
    hidden.clmi parsed
    main.clm parsed
    -- the struct of an included file
    error 99..100: too many values for `int[1]`
    shapes.clm parsed
    hidden.clmi kept
    main.clm parsed
    shapes.clm parsed
    hidden.clmi kept
    main.clm parsed
    error 152..154: missing members in initializer of `Pair`
    shapes.clm parsed
    hidden.clmi kept
    main.clm parsed
    shapes.clm parsed
    hidden.clmi kept
    main.clm parsed
    shapes.clm parsed
    hidden.clmi kept
    main.clm parsed
    -- the struct of an interface
    error 223..224: too many values for `int[1]`
    shapes.clm kept
    hidden.clmi parsed
    main.clm parsed
    shapes.clm kept
    hidden.clmi parsed
    main.clm parsed
    shapes.clm kept
    hidden.clmi parsed
    main.clm parsed
    shapes.clm kept
    hidden.clmi parsed
    main.clm parsed
    -- seen from the module of the interface
    hidden.clmi kept
    hidden.clm parsed
    error 41..42: too many values for `int[1]`
    hidden.clmi parsed
    hidden.clm parsed
    hidden.clmi parsed
    hidden.clm parsed
    hidden.clmi parsed
    hidden.clm parsed
    hidden.clmi parsed
    hidden.clm parsed
    |}]

let%expect_test "a constexpr function of another file gives a length" =
  let checks = start () in
  (* `main` reaches `low` only through `table`. *)
  let low ?(helper = "n + OFFSET") ?(offset = 0) ?(plain = 1) () =
    ( "low.clm",
      Format.asprintf
        {|constexpr int OFFSET = %d;
constexpr int helper(int n) { return %s; }
constexpr int cells(int n) { return helper(n); }
int plain() { return %d; }
|}
        offset helper plain )
  in
  let table ?(body = "low::cells(n)") () =
    ( "table.clm",
      Format.asprintf
        {|module low = #include "low";
constexpr int cells(int n) { return %s; }
|}
        body )
  in
  let main =
    ( "main.clm",
      {|module table = #include "table";
int[table::cells(2)] numbers = { 1, 2 };
|}
    )
  in
  let check_with ?(low = low ()) ?(table = table ()) () =
    check checks [ low; table; main ]
  in
  check_with ();
  check_with ();
  print_endline "-- the body of the function that main calls";
  check_with ~table:(table ~body:"low::cells(n) - 1" ()) ();
  check_with ();
  print_endline "-- a private function of a file that main does not include";
  check_with ~low:(low ~helper:"n - 1" ()) ();
  check_with ();
  print_endline "-- a constant there";
  check_with ~low:(low ~offset:(-1) ()) ();
  check_with ();
  print_endline "-- a function that no constant calls";
  check_with ~low:(low ~plain:2 ()) ();
  check_with ();
  print_endline "-- a body that stops";
  check_with ~low:(low ~helper:"n / (n - 2)" ()) ();
  check_with ();
  print_endline "-- a body with an error";
  check_with ~low:(low ~helper:"missing" ()) ();
  check_with ~low:(low ~helper:"missing" ()) ();
  check_with ~table:(table ~body:"nullptr" ()) ();
  check_with ~table:(table ~body:"1 +" ()) ();
  check_with ();
  [%expect
    {|
    low.clm parsed
    table.clm parsed
    main.clm parsed
    low.clm kept
    table.clm kept
    main.clm parsed
    -- the body of the function that main calls
    error 69..70: too many values for `int[1]`
    low.clm kept
    table.clm parsed
    main.clm parsed
    low.clm kept
    table.clm parsed
    main.clm parsed
    -- a private function of a file that main does not include
    error 69..70: too many values for `int[1]`
    low.clm parsed
    table.clm parsed
    main.clm parsed
    low.clm parsed
    table.clm parsed
    main.clm parsed
    -- a constant there
    error 69..70: too many values for `int[1]`
    low.clm parsed
    table.clm parsed
    main.clm parsed
    low.clm parsed
    table.clm parsed
    main.clm parsed
    -- a function that no constant calls
    low.clm parsed
    table.clm parsed
    main.clm parsed
    low.clm parsed
    table.clm parsed
    main.clm parsed
    -- a body that stops
    error 37..52: evaluation of the length of an array failed
    low.clm parsed
    table.clm parsed
    main.clm parsed
    low.clm parsed
    table.clm parsed
    main.clm parsed
    -- a body with an error
    low.clm parsed
    table.clm parsed
    main.clm parsed
    low.clm kept
    table.clm kept
    main.clm parsed
    low.clm parsed
    table.clm parsed
    main.clm parsed
    low.clm kept
    table.clm parsed
    main.clm parsed
    low.clm kept
    table.clm parsed
    main.clm parsed
    |}]

let%expect_test "a constexpr function of an interface gives a length" =
  (* The checks of each file are on their own, as [check] compares one with that
     before it. `main` reaches `table` only through `middle`. *)
  let table ?(body = "n + OFFSET") ?(offset = 0) () =
    ( "table.clmi",
      Format.asprintf
        {|constexpr int OFFSET = %d;
constexpr int cells(int n) { return %s; }
int plain();
|}
        offset body )
  in
  let implementation ?(plain = 1) () =
    ( "table.clm",
      Format.asprintf
        {|int[cells(2)] numbers = { 1, 2 };
int plain() { return %d; }
|} plain
    )
  in
  let middle =
    ( "middle.clm",
      {|module table = #include "table";
constexpr int cells(int n) { return table::cells(n); }
|}
    )
  in
  let main =
    ( "main.clm",
      {|module middle = #include "middle";
int[middle::cells(2)] numbers = { 1, 2 };
|}
    )
  in
  let user = start () and own = start () in
  let check_with ?(table = table ()) ?(implementation = implementation ()) () =
    let files = [ table; implementation; middle; main ] in
    check user files;
    check ~root:"table.clm" own files
  in
  check_with ();
  check_with ();
  print_endline "-- the implementation";
  check_with ~implementation:(implementation ~plain:2 ()) ();
  print_endline "-- the body of the function";
  check_with ~table:(table ~body:"n - 1" ()) ();
  check_with ();
  print_endline "-- a constant there";
  check_with ~table:(table ~offset:(-1) ()) ();
  check_with ();
  print_endline "-- a body that stops";
  check_with ~table:(table ~body:"n / (n - 2)" ()) ();
  check_with ();
  print_endline "-- a body with an error";
  check_with ~table:(table ~body:"missing" ()) ();
  check_with ~table:(table ~body:"missing" ()) ();
  check_with ();
  [%expect
    {|
    table.clmi parsed
    middle.clm parsed
    main.clm parsed
    table.clmi parsed
    table.clm parsed
    table.clmi kept
    middle.clm kept
    main.clm parsed
    table.clmi kept
    table.clm parsed
    -- the implementation
    table.clmi kept
    middle.clm kept
    main.clm parsed
    table.clmi kept
    table.clm parsed
    -- the body of the function
    error 72..73: too many values for `int[1]`
    table.clmi parsed
    middle.clm parsed
    main.clm parsed
    error 29..30: too many values for `int[1]`
    table.clmi parsed
    table.clm parsed
    table.clmi parsed
    middle.clm parsed
    main.clm parsed
    table.clmi parsed
    table.clm parsed
    -- a constant there
    error 72..73: too many values for `int[1]`
    table.clmi parsed
    middle.clm parsed
    main.clm parsed
    error 29..30: too many values for `int[1]`
    table.clmi parsed
    table.clm parsed
    table.clmi parsed
    middle.clm parsed
    main.clm parsed
    table.clmi parsed
    table.clm parsed
    -- a body that stops
    error 39..55: evaluation of the length of an array failed
    table.clmi parsed
    middle.clm parsed
    main.clm parsed
    error 4..12: evaluation of the length of an array failed
    table.clmi parsed
    table.clm parsed
    table.clmi parsed
    middle.clm parsed
    main.clm parsed
    table.clmi parsed
    table.clm parsed
    -- a body with an error
    table.clmi parsed
    middle.clm parsed
    main.clm parsed
    table.clmi parsed
    table.clm parsed
    table.clmi kept
    middle.clm kept
    main.clm parsed
    table.clmi kept
    table.clm parsed
    table.clmi parsed
    middle.clm parsed
    main.clm parsed
    table.clmi parsed
    table.clm parsed
    |}]

let%expect_test "files with other contents call the functions of one file" =
  let checks = start () in
  let low = ("low.clm", {|constexpr int divide(int n) { return 8 / n; }
|}) in
  let caller name n =
    ( name,
      Format.asprintf
        {|module low = #include "low";
int[low::divide(%d)] numbers = { 1, 2 };
|}
        n )
  in
  let main =
    ( "main.clm",
      {|module left = #include "left";
module right = #include "right";
int first() { return left::numbers[0] + right::numbers[0]; }
|}
    )
  in
  let check_with ?(root = "main.clm") ~left ~right () =
    check ~root checks
      [ low; caller "left.clm" left; caller "right.clm" right; main ]
  in
  check_with ~left:4 ~right:4 ();
  check_with ~left:4 ~right:0 ();
  check_with ~root:"right.clm" ~left:4 ~right:0 ();
  check_with ~root:"left.clm" ~left:4 ~right:0 ();
  check_with ~left:8 ~right:4 ();
  check_with ~left:4 ~right:4 ();
  [%expect
    {|
    low.clm parsed
    left.clm parsed
    right.clm parsed
    main.clm parsed
    low.clm kept
    left.clm kept
    right.clm parsed
    main.clm parsed
    error 33..47: evaluation of the length of an array failed
    low.clm kept
    right.clm parsed
    low.clm kept
    left.clm parsed
    low.clm kept
    left.clm parsed
    right.clm parsed
    main.clm parsed
    low.clm kept
    left.clm parsed
    right.clm kept
    main.clm parsed
    |}]
