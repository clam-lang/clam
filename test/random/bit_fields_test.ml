(* Bit-fields of every type and many widths, in a struct of a C header and in one
   of Clam. Each gets its largest and its smallest value and is moved around them,
   as here for `unsigned long f : 40`, and is printed after each step:

     s.f = 1099511627775;     s.f = one;     s.f++;     s.f -= one;  *)

type field = {
  name : string;
  ty : string;
  width : int;
  least : Z.t;
  largest : Z.t;
}

let types =
  let both width name = [ (`Signed, name, width); (`Unsigned, name, width) ] in
  List.concat [ both 8 "char"; both 16 "short"; both 32 "int"; both 64 "long" ]
  @ both 64 "long long"

let widths = [ 1; 2; 7; 8; 9; 15; 16; 17; 31; 32; 33; 40; 63; 64 ]

let fields =
  List.concat_map
    (fun (signedness, name, size) ->
      widths
      |> List.filter (fun width -> width <= size)
      |> List.map (fun width ->
          let field prefix least largest =
            { name = ""; ty = prefix ^ name; width; least; largest }
          in
          match signedness with
          | `Unsigned -> field "unsigned " Z.zero Z.(pred (one lsl width))
          | `Signed ->
              let half = Z.(one lsl Int.pred width) in
              field "signed " (Z.neg half) (Z.pred half)))
    types
  |> List.mapi (fun i field -> { field with name = Format.asprintf "f%d" i })

(* C has no literal for the smallest `long`. *)
let literal value =
  if Z.fits_int64 value && not (Z.equal value (Z.of_int64 Int64.min_int)) then
    Z.to_string value
  else if Z.sign value < 0 then
    Format.asprintf "(%a - 1)" Z.pp_print (Z.succ value)
  else Format.asprintf "%au" Z.pp_print value

(* Each statement, and the value of the field after it. *)
let steps { name; least; largest; _ } =
  let field = "s." ^ name in
  let set value = (Format.asprintf "%s = %s;" field (literal value), value) in
  let from_least =
    [
      set least;
      (field ^ "++;", Z.succ least);
      (field ^ " -= one;", least);
      (field ^ " += 1;", Z.succ least);
    ]
  in
  let from_largest =
    [
      set largest;
      (field ^ "--;", Z.pred largest);
      (field ^ " += one;", largest);
      (field ^ " -= 1;", Z.pred largest);
    ]
  in
  let variable name value =
    if Z.leq least value && Z.leq value largest then
      [ (Format.asprintf "%s = %s;" field name, value) ]
    else []
  in
  from_least @ from_largest @ variable "zero" Z.zero @ variable "one" Z.one
  @ variable "minus" Z.minus_one

let shown object_ { name; least; _ } =
  if Z.sign least < 0 then
    Format.asprintf {|stdio::printf(c"%%lld\n", (long long)%s.%s);|} object_
      name
  else
    Format.asprintf {|stdio::printf(c"%%llu\n", (unsigned long long)%s.%s);|}
      object_ name

let program ~declared ~ty =
  let start = List.map (fun { largest; _ } -> literal largest) fields in
  let tested field =
    shown "start" field
    :: List.concat_map
         (fun (statement, _) -> [ statement; shown "s" field ])
         (steps field)
  in
  Format.asprintf
    {|module stdio = #include "<stdio.h>";
%s
int main() {
    %s s = {};
    %s start = { %s };
    int zero = 0;
    int one = 1;
    int minus = -1;
    %s
    return 0;
}
|}
    declared ty ty (String.concat ", " start)
    (String.concat "\n    " (List.concat_map tested fields))

let expected =
  List.concat_map
    (fun field ->
      field.largest :: List.map (fun (_, value) -> value) (steps field))
    fields
  |> List.map Z.to_string

let members =
  fields
  |> List.map (fun { name; ty; width; _ } ->
      Format.asprintf "%s %s : %d;\n" ty name width)
  |> String.concat ""

let lines_of program =
  let lines, _ =
    Process.fold_lines (At program) [] ~init:[] ~f:(fun lines line ->
        line :: lines)
  in
  List.rev lines

let test ~declared ~ty =
  Checked.in_new_directory (fun () ->
      Checked.write "bits.h" ("struct bits {\n" ^ members ^ "};\n");
      Checked.write "main.clm" (program ~declared ~ty);
      match Checked.compile ~root:"main.clm" [] with
      | Error report -> print_endline report
      | Ok program ->
          let lines = lines_of program in
          let wrong =
            List.filter
              (fun (line, expected) -> not (String.equal line expected))
              (List.combine lines expected)
          in
          List.iter
            (fun (line, expected) ->
              Format.printf "%s, and not %s@." line expected)
            wrong;
          (* Counted once, to be printed. *)
          let count list = (List.length [@alert "-slow_search"]) list in
          Format.printf "%d fields, %d values" (count fields) (count lines))

let%expect_test "in a struct of a C header" =
  test ~declared:{|module h = #include "bits.h";|} ~ty:"struct h::bits";
  [%expect {| 98 fields, 1122 values |}]

let%expect_test "in a struct of Clam" =
  test ~declared:("type Bits = struct {\n" ^ members ^ "};") ~ty:"Bits";
  [%expect {| 98 fields, 1122 values |}]
