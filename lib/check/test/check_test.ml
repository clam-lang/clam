let rec pp_constant ppf : Typed.constant -> unit = function
  | Int_value n -> Format.pp_print_int ppf n
  | Bool_value b -> Format.pp_print_bool ppf b
  | Null_value -> Format.pp_print_string ppf "null"
  | Address { variable; members } ->
      let pp_member ppf (member : Typed.member) =
        Format.fprintf ppf ".%s" member.name
      in
      Format.fprintf ppf "&%a%a" Symbol.pp variable
        (Format.pp_print_list ~pp_sep:(fun _ () -> ()) pp_member)
        members
  | Struct_value values ->
      let pp_sep ppf () = Format.pp_print_string ppf ", " in
      Format.fprintf ppf "{%a}"
        (Format.pp_print_list ~pp_sep pp_constant)
        values

(* Check [src] and print the value of each variable of the module. *)
let show src =
  let { Front_end.typed; _ } = Front_end.check src in
  typed.variables
  |> List.iter (fun ({ symbol; value; _ } : Typed.variable) ->
      Format.printf "%a = %a@." Symbol.pp symbol pp_constant value)

let%expect_test "integer literals and character constants" =
  show
    "int a = 1'000; int b = 0x1F; int c = 0b101; int d = 017; int e = 0; int f \
     = 'a'; int g = '\\n'; int h = '\\0'; int i = '\\'';";
  [%expect
    {|
    a#0 = 1000
    b#1 = 31
    c#2 = 5
    d#3 = 15
    e#4 = 0
    f#5 = 97
    g#6 = 10
    h#7 = 0
    i#8 = 39
    |}]

let%expect_test "a literal takes the type that is required" =
  show "bool a = 1; bool b = 0; int c = true ? 1 : 2; bool d = 1 == true;";
  [%expect {|
    a#0 = true
    b#1 = false
    c#2 = 1
    d#3 = true
    |}]

let%expect_test "arithmetic" =
  show
    "int a = -7 / 2; int b = -7 % 2; int c = -8 >> 1; int d = 5 & 3 | 8 ^ 1; \
     int e = ~0; int f = 1 << 30; int g = +(2 - 5) * 3;";
  [%expect
    {|
    a#0 = -3
    b#1 = -1
    c#2 = -4
    d#3 = 9
    e#4 = -1
    f#5 = 1073741824
    g#6 = -9
    |}]

let%expect_test "comparisons and logical operators" =
  show
    "bool a = 1 < 2; bool b = 2 <= 1; bool c = 1 != 1; bool d = !5; bool e = 1 \
     && 2; bool f = 0 || false; bool g = false < true;";
  [%expect
    {|
    a#0 = true
    b#1 = false
    c#2 = false
    d#3 = false
    e#4 = true
    f#5 = false
    g#6 = true
    |}]

let%expect_test "what is not selected is not evaluated" =
  show
    "bool a = true || 1 / 0 == 1; bool b = false && 1 / 0 == 1; int c = false \
     ? 1 / 0 : 3;";
  [%expect {|
    a#0 = true
    b#1 = false
    c#2 = 3
    |}]

let%expect_test "a variable with no initializer is zero" =
  show "int a; bool b;";
  [%expect {|
    a#0 = 0
    b#1 = false
    |}]

let%expect_test "an operand with an error is reported once" =
  show "int a = missing + 1 * (missing - 2); bool b = -(1 + true);";
  [%expect
    {|
    error 8..15: nothing named `missing` is in scope
    error 23..30: nothing named `missing` is in scope
    error 48..56: the operands of an arithmetic operator must not be `bool`
    |}]

let%expect_test "structs and addresses" =
  show
    "type P = struct { int x; int y; }; type L = struct { P from; P*? to; }; P \
     a = { .y = 2 }; L b = { { 1, 2 }, &a }; L c; int* d = &b.from.y; void* e \
     = &(*&a).x; P*? f = nullptr; bool h = !&a; L i = { .to = &c.from, .from = \
     (P){ 3 } };";
  [%expect
    {|
    a#2 = {0, 2}
    b#3 = {{1, 2}, &a#2}
    c#4 = {{0, 0}, null}
    d#5 = &b#3.from.y
    e#6 = &a#2.x
    f#7 = null
    h#8 = false
    i#9 = {{3, 0}, &c#4.from}
    |}]
