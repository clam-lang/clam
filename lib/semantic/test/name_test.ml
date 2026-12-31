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

let analysis =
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
    [ (Path.of_string "shape.clmi", shape); (Path.of_string "main.clm", main) ]
  in
  match Driver.analyse options ~open_files (Path.of_string "main.clm") with
  | Ok analysis -> analysis
  | Error failure -> failwith failure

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
