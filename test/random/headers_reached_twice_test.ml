(* Every pair of ways for `main.clm` to reach a header, as through `lib.clm` and
   by its own `#include`. What is the same has to be known as the same:

     types      those of one file, however it was reached
     functions  those of one import: `wrap.h` includes `h.h`, but a macro before
                that could change what it declares

   So of two names that can both be meant, `thing` in `using module a; using
   module b;` is ambiguous unless both are of one import. *)

type header = H | Wrap_around_h | Copy_of_h

type way = {
  name : string;
  declarations : string list;
  path : string;
  header : header;
}

let own_include = {|module h = #include "h.h";|}
let include_liba = {|module liba = #include "liba";|}

let ways =
  [
    { name = "own"; declarations = [ own_include ]; path = "h"; header = H };
    {
      name = "again";
      declarations = [ {|module again = #include "h.h";|} ];
      path = "again";
      header = H;
    };
    {
      name = "dotted";
      declarations = [ {|module dotted = #include "./h.h";|} ];
      path = "dotted";
      header = H;
    };
    {
      name = "liba";
      declarations = [ include_liba ];
      path = "liba::h";
      header = H;
    };
    {
      name = "libb";
      declarations = [ {|module libb = #include "libb";|} ];
      path = "libb::h";
      header = H;
    };
    {
      name = "alias";
      declarations = [ include_liba; "module alias = liba::h;" ];
      path = "alias";
      header = H;
    };
    {
      name = "between";
      declarations = [ {|module between = #include "between";|} ];
      path = "between::liba::h";
      header = H;
    };
    {
      name = "wrap";
      declarations = [ {|module w = #include "wrap.h";|} ];
      path = "w";
      header = Wrap_around_h;
    };
    {
      name = "libw";
      declarations = [ {|module libw = #include "libw";|} ];
      path = "libw::w";
      header = Wrap_around_h;
    };
    {
      name = "libo";
      declarations = [ {|module libo = #include "libo";|} ];
      path = "libo::h";
      header = Copy_of_h;
    };
  ]

let files =
  let declarations =
    {|
static inline int thing(void) { return 1; }
typedef struct { int x; } Point;
enum color { RED, GREEN };
|}
  in
  [
    ("h.h", "#pragma once\n" ^ declarations);
    ("other.h", "#pragma once\n" ^ declarations);
    ("wrap.h", "#pragma once\n#include \"h.h\"\n");
    ("liba.clm", own_include);
    ("libb.clm", own_include);
    ("libw.clm", {|module w = #include "wrap.h";|});
    ("libo.clm", {|module h = #include "other.h";|});
    ("between.clm", include_liba);
  ]

type use = Both_opened | Both_named | Mixed

let is_right a b = function
  | Both_opened | Both_named -> a.header = b.header
  | Mixed -> a.header = Copy_of_h = (b.header = Copy_of_h)

let declarations a b =
  List.filter
    (fun declaration ->
      not (List.exists (String.equal declaration) a.declarations))
    b.declarations
  |> List.append a.declarations |> String.concat "\n"

let program a b use =
  let usings, body =
    match use with
    | Both_opened ->
        ( Format.asprintf "using module %s;\nusing module %s;" a.path b.path,
          "Point p = { thing() };" )
    | Both_named ->
        ( Format.asprintf
            {|using %s::thing;
using %s::thing;
using %s::Point;
using %s::Point;|}
            a.path b.path a.path b.path,
          "Point p = { thing() };" )
    | Mixed ->
        ( "",
          Format.asprintf
            {|%s::Point p = { %s::thing() };
    %s::Point q = p;
    enum %s::color c = %s::GREEN;|}
            a.path b.path b.path a.path b.path )
  in
  Format.asprintf "%s\n%s\nint main() {\n    %s\n    return 0;\n}\n"
    (declarations a b) usings body

let rec pairs = function
  | [] -> []
  | way :: rest -> List.map (fun other -> (way, other)) rest @ pairs rest

let check (right, wrong) ((a, b), use) =
  let text = program a b use in
  Checked.write "main.clm" text;
  match (Checked.check [ "main.clm" ], is_right a b use) with
  | Accepted, true -> (right + 1, wrong)
  | Rejected _, false -> (right, wrong + 1)
  | Accepted, false ->
      Format.printf "%s and %s: two things are taken for one@.%s" a.name b.name
        text;
      (right, wrong)
  | (Rejected { report; _ } | Raised report), _ ->
      Format.printf "%s and %s: %s@.%s" a.name b.name report text;
      (right, wrong)

let%expect_test "a header that is reached in two ways is one" =
  let right, wrong =
    Checked.in_new_directory (fun () ->
        List.iter (fun (name, text) -> Checked.write name text) files;
        List.concat_map
          (fun pair ->
            List.map (fun use -> (pair, use)) [ Both_opened; Both_named; Mixed ])
          (pairs ways)
        |> List.fold ~init:(0, 0) check)
  in
  Format.printf "%d right, %d with an error@." right wrong;
  [%expect {| 80 right, 55 with an error |}]
