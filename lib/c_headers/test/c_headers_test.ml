(* A reading that the cache gives back has all that compiling a module asks for:
   layouts, how C writes each struct, its header and the macros. *)

module Body_id = Symbol.Body_id

let configuration : C_headers.configuration =
  { include_paths = []; system_paths = []; defines = [] }

let print_struct headers id (body : Ty.body) =
  let commas to_string items = String.concat ", " (List.map to_string items) in
  let or_none = Option.value ~default:"(none)" in
  match (body, C_headers.struct_in_c headers id) with
  | ( ( Members { layout = Some { size; alignment; offsets }; _ }
      | Alternatives { layout = Some { size; alignment; offsets }; _ } ),
      Some { written; members } ) ->
      Format.printf "%s: %d bytes, aligned to %d, %s at bits %s@."
        (or_none written) size alignment (commas or_none members)
        (commas Int.to_string offsets);
      C_headers.headers_with_struct headers id ~included:C_include.Set.empty
      |> Option.iter (fun ({ headers = { names; _ }; _ } : C_include.entity) ->
          Format.printf "  from %s@." (commas Fun.id names))
  | _ -> print_endline "a struct with no layout or no name in C"

(* One check of a module that includes the headers [names], each by itself. *)
let check cache directory names =
  let headers = C_headers.create (Every (Some cache)) ~project_root:directory in
  let types_of name : Interface.t =
    match
      C_headers.import headers configuration Compiled_module ~directory [ name ]
    with
    | Ok { types; _ } -> types
    | Error reasons ->
        List.iter print_endline reasons;
        Interface.empty
  in
  let { structs; _ } : Interface.t =
    List.map types_of names
    |> List.fold ~init:Interface.empty C_headers.join_types
  in
  Body_id.Map.iter (print_struct headers) structs;
  Format.printf "macros: %s@."
    (C_headers.macros headers |> String.Set.to_list
    |> List.filter (fun name -> not (String.starts_with ~prefix:"_" name))
    |> String.concat " ")

let%expect_test "a header that the cache has is known in full until it changes"
    =
  Fs.with_temporary_directory ~prefix:"c-headers" @@ fun directory ->
  let write name = Fs.write Path.(directory / name) in
  let cache = C_headers.Cache.create () in
  write "shape.h"
    {|#pragma once
#define SIDES 4
#pragma pack(1)
struct shape { char kind; int area; struct { int x; } corner; };
#pragma pack()
|};
  write "pair.h" {|#pragma once
typedef struct { char c; long n; } Pair;
|};
  check cache directory [ "shape.h"; "pair.h" ];
  [%expect
    {|
    struct shape: 9 bytes, aligned to 1, kind, area, corner at bits 0, 8, 40
      from shape.h
    Pair: 16 bytes, aligned to 8, c, n at bits 0, 64
      from pair.h
    typeof_unqual((*(struct shape*)0).corner): 4 bytes, aligned to 1, x at bits 0
      from shape.h
    macros: SIDES
    |}];
  (* Nothing is read again, and all is as before. *)
  check cache directory [ "shape.h"; "pair.h" ];
  [%expect
    {|
    struct shape: 9 bytes, aligned to 1, kind, area, corner at bits 0, 8, 40
      from shape.h
    Pair: 16 bytes, aligned to 8, c, n at bits 0, 64
      from pair.h
    typeof_unqual((*(struct shape*)0).corner): 4 bytes, aligned to 1, x at bits 0
      from shape.h
    macros: SIDES
    |}];
  write "shape.h"
    {|#pragma once
#define CORNERS 4
struct shape { char kind; long area; };
|};
  check cache directory [ "shape.h"; "pair.h" ];
  [%expect
    {|
    struct shape: 16 bytes, aligned to 8, kind, area at bits 0, 64
      from shape.h
    Pair: 16 bytes, aligned to 8, c, n at bits 0, 64
      from pair.h
    macros: CORNERS
    |}]

let%expect_test "a typedef gives the place its alignment" =
  Fs.with_temporary_directory ~prefix:"c-headers" @@ fun directory ->
  Fs.write
    Path.(directory / "own.h")
    {|
struct desc { long addr; int len; };
typedef struct desc desc_t __attribute__((aligned(16)));
typedef desc_t again;
typedef desc_t less_than_that __attribute__((aligned(2)));
typedef desc_t pair[2];
typedef struct desc no_more __attribute__((aligned(8)));
typedef struct { int a; } own __attribute__((aligned(4)));
typedef const int *name __attribute__((aligned(32)));
typedef int odd __attribute__((aligned(1)));
struct unknown;
typedef struct unknown hidden __attribute__((aligned(16)));

struct all {
  desc_t value;
  desc_t *pointer;
  again *alias;
  less_than_that *less;
  pair *both;
  no_more *same;
  own *untagged;
  name text;
  name *texts;
  const odd *number;
  odd *const *numbers;
  void (*visit)(desc_t *at, desc_t by_value);
  hidden *not_complete;
  int member __attribute__((aligned(16)));
};
|};
  let headers = C_headers.create (Every None) ~project_root:directory in
  (match
     C_headers.import headers configuration Compiled_module ~directory
       [ "own.h" ]
   with
  | Error reasons -> List.iter print_endline reasons
  | Ok { types = { structs; _ }; _ } ->
      let print ({ name; slot; _ } : Ty.member) =
        Format.printf "%s: %a@." (Option.value name ~default:"") Ty.pp_slot slot
      in
      Body_id.Map.iter
        (fun _ body -> Iarray.iter print (Ty.members_of body))
        structs);
  [%expect
    {|
    value: alignas(16) struct desc
    pointer: alignas(16) struct desc*?
    alias: alignas(16) struct desc*?
    less: alignas(2) struct desc*?
    both: alignas(16) struct desc[2]*?
    same: struct desc*?
    untagged: own*?
    text: const int*? alignas(32)
    texts: const int*? alignas(32)*?
    number: alignas(1) const int*?
    numbers: alignas(1) int*? const*?
    visit: void(alignas(16) struct desc*?, struct desc)*?
    not_complete: struct unknown*?
    member: int
    addr: long
    len: int
    a: int
    |}]

let%expect_test "headers in brackets are the same from every directory" =
  let same names =
    let from directory =
      C_include.make ~directory:(Path.of_string directory) ~defines:[] names
    in
    Format.printf "%s: %b@." (String.concat ", " names)
      (C_include.equal (from "app") (from "app/ui"))
  in
  same [ "<stdio.h>" ];
  same [ "point.h" ];
  same [ "<stdio.h>"; "point.h" ];
  [%expect
    {|
    <stdio.h>: true
    point.h: false
    <stdio.h>, point.h: false
    |}]
