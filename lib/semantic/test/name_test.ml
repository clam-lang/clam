let shape = {|type Point = struct { int x; int y; };
int sum(Point* p);
|}

let main =
  {|module shape = #include "shape";

int area(shape::Point* p) {
    auto copy = *p;
    return shape::sum(p) + copy.x;
}
|}

let analyse files =
  let options : Driver.options =
    {
      project_root = Path.here;
      include_paths = [];
      defines = [];
      verify = false;
      line_directives = false;
    }
  in
  let open_files =
    List.map (fun (name, text) -> (Path.of_string name, text)) files
  in
  match Driver.analyse options ~open_files (Path.of_string "main.clm") with
  | Ok analysis -> analysis
  | Error failure -> failwith failure

let analysis = analyse [ ("shape.clmi", shape); ("main.clm", main) ]

let pp_referent ppf : Semantic.Referent.t -> unit = function
  | Symbol symbol -> Format.fprintf ppf "symbol %a" Symbol.pp symbol
  | Module { name; _ } -> Format.fprintf ppf "module %s" name
  | Functor _ -> Format.fprintf ppf "a functor"
  | Module_type { name; _ } -> Format.fprintf ppf "module type %s" name
  | Member { name; index; _ } ->
      Format.fprintf ppf "member %s, the %d of its body" name index

let print_name_at byte =
  let offset = Source.Offset.of_int byte in
  match Semantic.Name.at analysis offset with
  | None -> Format.printf "%d: nothing@." byte
  | Some { span; referent } ->
      Format.printf "%d: `%s` at %a is %a@." byte
        (Source.Span.text main span)
        Source.Span.pp span pp_referent referent

let%expect_test "the name at an offset, and what it stands for" =
  List.iter print_name_at
    [
      7 (* the declaration of a module *);
      18 (* the `#include` of it stands for the module too *);
      52 (* a type in a declaration at the top level *);
      75 (* just after `copy`: the name that ends there *);
      86 (* `return`, which is no name *);
      96;
      100;
      115 (* a member, which the check found from the type of `copy` *);
    ];
  [%expect
    {|
    7: `shape` at 7..12 is module shape
    18: `#include` at 15..23 is module shape
    52: `Point` at 50..55 is symbol Point#0
    75: `copy` at 71..75 is symbol copy#2
    86: nothing
    96: `shape` at 93..98 is module shape
    100: `sum` at 100..103 is symbol sum#1
    115: `x` at 114..115 is member x, the 0 of its body
    |}]

let%expect_test "the names spelled one way" =
  let copies = Semantic.Name.spelled analysis "copy" in
  List.iter
    (fun ({ span; referent } : Semantic.Name.t) ->
      Format.printf "%a: %a@." Source.Span.pp span pp_referent referent)
    copies;
  (match copies with
  | [ declared; used ] ->
      Format.printf "the same: %b@."
        (Semantic.Referent.same declared.referent used.referent)
  | _ -> Format.printf "%d names@." (List.length copies));
  [%expect
    {|
    71..75: symbol copy#2
    109..113: symbol copy#2
    the same: true
    |}]

let%expect_test "the `::` of a path gives the name after it" =
  (* A known oddity, kept as it is: the offset 49 is on the `::` of
     `shape::Point`, and the name found is that token, standing for `Point`. *)
  print_name_at 49;
  [%expect {| 49: `::` at 48..50 is symbol Point#0 |}]

let%expect_test "the word of the name at an offset" =
  let print_word_at byte =
    let word = Semantic.Name.word_at analysis (Source.Offset.of_int byte) in
    Format.printf "%d: %s@." byte (Option.value ~default:"none" word)
  in
  (* `sum` in `shape::sum` *)
  print_word_at 100;
  (* `#include`, which stands for `shape` but is no name *)
  print_word_at 18;
  (* `return`, where there is no name *)
  print_word_at 86;
  [%expect {|
    100: sum
    18: none
    86: none
    |}]

let modules =
  {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module int_ord {
    type Key = int;

    int compare(int a, int b) { return a - b; }
}

module elem {
    type Key = char;
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key* key; };
}

module a = cell(int_ord);
module s : Ord<Key = int> = int_ord;

type Point = struct { int x; int y; };
|}

let modules_analysis = analyse [ ("main.clm", modules) ]

(* The name at the start of the only [snippet] in [modules]. *)
let name_at_snippet snippet =
  let starts = ref [] in
  String.iteri
    (fun i _ ->
      if
        i + String.length snippet <= String.length modules
        && String.equal (String.sub modules i (String.length snippet)) snippet
      then starts := i :: !starts)
    modules;
  match !starts with
  | [ start ] -> Semantic.Name.at modules_analysis (Source.Offset.of_int start)
  | [] | _ :: _ :: _ -> failwith ("not exactly one " ^ snippet)

let print_name_at_snippet snippet =
  match name_at_snippet snippet with
  | None -> Format.printf "%s: nothing@." snippet
  | Some { span; referent } ->
      Format.printf "%s: `%s` is %a@." snippet
        (Source.Span.text modules span)
        pp_referent referent

let%expect_test "functors, module types and declared members" =
  (* a functor where it is applied *)
  print_name_at_snippet "cell(int_ord)";
  (* the module type, and not the module `s` *)
  print_name_at_snippet "Ord<Key";
  (* the `Key` of `Ord` *)
  print_name_at_snippet "Key = int>";
  (* the parameter `elem`, and not the module `elem` of the file *)
  print_name_at_snippet "elem::Key* key";
  (match (name_at_snippet "elem::Key* key", name_at_snippet "elem {") with
  | Some parameter, Some file_module ->
      Format.printf "the same as the module `elem` of the file: %b@."
        (Semantic.Referent.same parameter.referent file_module.referent)
  | _ -> Format.printf "not found@.");
  (* a member where it is declared *)
  print_name_at_snippet "x; int y;";
  [%expect
    {|
    cell(int_ord): `cell` is a functor
    Ord<Key: `Ord` is module type Ord
    Key = int>: `Key` is symbol Key#1
    elem::Key* key: `elem` is module elem
    the same as the module `elem` of the file: false
    x; int y;: `x` is member x, the 0 of its body
    |}]

let%expect_test "a name that stands for nothing is not spelled" =
  let analysis =
    analyse [ ("main.clm", {|int f() {
    return missing;
}
|}) ]
  in
  Format.printf "%d names@."
    (List.length (Semantic.Name.spelled analysis "missing"));
  [%expect {| 0 names |}]

let%expect_test "every name in a file" =
  (* `module`, `#include` and the `::` of a path stand for a module or a symbol
     at an offset, but are no names, so they are not listed. *)
  List.iter
    (fun ({ span; referent } : Semantic.Name.t) ->
      Format.printf "%a `%s`: %a@." Source.Span.pp span
        (Source.Span.text main span)
        pp_referent referent)
    (Semantic.Name.all analysis);
  [%expect
    {|
    7..12 `shape`: module shape
    38..42 `area`: symbol area#0
    43..48 `shape`: module shape
    50..55 `Point`: symbol Point#0
    57..58 `p`: symbol p#1
    71..75 `copy`: symbol copy#2
    79..80 `p`: symbol p#1
    93..98 `shape`: module shape
    100..103 `sum`: symbol sum#1
    104..105 `p`: symbol p#1
    109..113 `copy`: symbol copy#2
    114..115 `x`: member x, the 0 of its body
    |}]
