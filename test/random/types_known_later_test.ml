(* A file that uses an abstract type of an interface, and something else for which
   the `.clm` is read, in any order:

     int use_total() { return lib::total() == lib::total() ? 1 : 0; }

     int use_module() {
         lib::s::Pair pair = { lib::total() };
         return pair.total == lib::total() ? 1 : 0;
     }

   What `lib::s::Pair` is has to be read in `lib.clm`, which also says that
   `lib::Total` is `other::Hidden`. `use_total` alone is no reason to read it. The
   type needs one name in the C of the file, also in what was made before `lib.clm`
   was read, or the C does not compile. `other::s::Pair` does the same to
   `other::Hidden`, which is `shape::Sum`.

   Each file here has some of the functions of [uses], in a random order. *)

open Choice

let modules =
  [
    ( "shape.clm",
      {|type Sum = struct { int n; };
type Pair = struct { Sum* total; };
|} );
    ( "other.clmi",
      {|type Hidden;

module s : {
    type Pair = struct { Hidden* total; };
};

Hidden* hidden();
|}
    );
    ( "other.clm",
      {|module shape = #include "shape";

type Hidden = shape::Sum;

module s = shape;

Hidden kept = { 9 };

Hidden* hidden() { return &kept; }
|}
    );
    ( "lib.clmi",
      {|module other = #include "other";

type Total;
type Fn;
type Row;
type Ptr;

module s : {
    type Pair = struct { Total* total; };
};

Total* total();
Fn* fn();
Row* row();
Ptr* ptr();
int read(Total* total);
|}
    );
    ( "lib.clm",
      {|type Total = other::Hidden;
type Fn = int(Total*)*;
type Row = Total*?[2];
type Ptr = Total*?;

module s {}

Fn kept_fn = read;
Row kept_row = { nullptr, nullptr };
Ptr kept_ptr = nullptr;

Total* total() { return other::hidden(); }

Fn* fn() { return &kept_fn; }

Row* row() { return &kept_row; }

Ptr* ptr() { return &kept_ptr; }

int read(Total* total) { return 1; }
|}
    );
    ( "wrap.clmi",
      {|module lib = #include "lib";

module w : {
    type Pair = struct { lib::Total* total; };
};
|}
    );
    ("wrap.clm", "module w = lib::s;\n");
  ]

type use = { name : string; text : string }
(** The function [name] in [text] gives 1. *)

let uses =
  [
    {
      name = "use_total";
      text =
        {|int use_total() {
    lib::Total* total = lib::total();
    return total == lib::total() ? 1 : 0;
}|};
    };
    {
      name = "use_struct";
      text =
        {|type Mine = struct { lib::Total* total; lib::Fn* fn; lib::Row* row; lib::Ptr* ptr; };

int use_struct() {
    Mine mine = { lib::total(), lib::fn(), lib::row(), lib::ptr() };
    return mine.total == lib::total() ? 1 : 0;
}|};
    };
    {
      name = "use_module";
      text =
        {|int use_module() {
    lib::s::Pair pair = { lib::total() };
    return lib::read(pair.total);
}|};
    };
    {
      name = "use_wrapped_module";
      text =
        {|int use_wrapped_module() {
    wrap::w::Pair pair = { lib::total() };
    return pair.total == lib::total() ? 1 : 0;
}|};
    };
    {
      name = "use_other_module";
      text =
        {|int use_other_module() {
    other::s::Pair pair = { other::hidden() };
    return pair.total == other::hidden() ? 1 : 0;
}|};
    };
    {
      name = "use_hidden";
      text =
        {|int use_hidden() {
    other::Hidden* hidden = other::hidden();
    return hidden == other::hidden() ? 1 : 0;
}|};
    };
    {
      name = "use_extern";
      text =
        {|extern void never_called(lib::Total* total, lib::Row* row, other::Hidden* hidden);

int use_extern() { return 1; }|};
    };
    {
      name = "use_global";
      text =
        {|lib::Total*? kept = nullptr;

int use_global() {
    kept = lib::total();
    return kept == lib::total() ? 1 : 0;
}|};
    };
  ]

let rec shuffled random = function
  | [] -> []
  | items ->
      let chosen = below random (List.length items) in
      let before, rest =
        List.partition_map
          (fun (i, item) -> if i = chosen then Left item else Right item)
          (List.mapi (fun i item -> (i, item)) items)
      in
      before @ shuffled random rest

let include_ name = Format.asprintf {|module %s = #include "%s";|} name name

(* Its `failed` gives how many of the functions do not give 1. *)
let order random =
  let chosen =
    match List.filter (fun _ -> happens random ~percent:60) uses with
    | [] -> uses
    | some -> shuffled random some
  in
  let sum =
    List.map (fun { name; _ } -> Format.asprintf " - %s()" name) chosen
    |> String.concat ""
  in
  List.map include_ [ "lib"; "other"; "wrap" ]
  @ List.map (fun { text; _ } -> text) chosen
  @ [ Format.asprintf "int failed() { return %d%s; }" (List.length chosen) sum ]
  |> String.concat "\n\n"

let main names =
  let print name =
    Format.asprintf {|    c::printf(c" %%d", %s::failed());|} name
  in
  ({|module c = #include "<stdio.h>";|} :: List.map include_ names)
  @ [ "int main() {" ] @ List.map print names @ [ "    return 0;"; "}" ]
  |> String.concat "\n"

let%expect_test "a type has one name, whenever its file is read" =
  let orders =
    List.init 40 (fun seed ->
        (Format.asprintf "order%d" seed, order (Random.State.make [| seed |])))
  in
  let names = List.map (fun (name, _) -> name) orders in
  let files = List.map (fun name -> name ^ ".clm") names in
  Checked.in_new_directory (fun () ->
      List.iter (fun (name, text) -> Checked.write name text) modules;
      List.iter (fun (name, text) -> Checked.write (name ^ ".clm") text) orders;
      Checked.write "main.clm" (main names);
      match
        Checked.compile ~root:"main.clm"
          ([ "shape.clm"; "other.clm"; "lib.clm"; "wrap.clm" ] @ files)
      with
      | Error said -> print_endline said
      | Ok executable ->
          let lines, _ =
            Process.fold_lines (At executable) [] ~init:[] ~f:(fun lines line ->
                line :: lines)
          in
          List.iter print_endline (List.rev lines));
  [%expect
    {| 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 |}]
