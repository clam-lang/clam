let pp_member ppf ({ index; name; _ } : Typed.member) =
  match name with
  | Some name -> Format.fprintf ppf ".%s" name
  | None -> Format.fprintf ppf ".%d" index

let rec pp_constant ppf : Typed.constant -> unit = function
  | Int_value { value; _ } -> Z.pp_print ppf value
  | Floating_value { value; _ } -> Floating.pp_value ppf value
  | Bool_value b -> Format.pp_print_bool ppf b
  | Null_value _ -> Format.pp_print_string ppf "null"
  | Function_address { symbol; _ } ->
      Format.fprintf ppf "&%s" (Symbol.name symbol)
  | Address address -> pp_address ppf address
  | Text_value { units; _ } -> pp_units ppf units
  | Struct_value values | Array_value values -> pp_braced ppf values
  | Union_value { member; value } ->
      Format.fprintf ppf "{%a = %a}" pp_member member pp_constant value
  | Case_value { case; payload; _ } ->
      Format.fprintf ppf "{%a%a}" pp_member case
        (Format.pp_print_option (fun ppf ->
             Format.fprintf ppf " = %a" pp_constant))
        payload
  | Zero_value -> Format.pp_print_string ppf "{}"
  | Slice_value { elements = Unnamed values; length; _ } ->
      Format.fprintf ppf "%a (%d)" pp_braced (Iarray.to_list values) length
  | Slice_value { elements = Starting_at address; length; _ } ->
      Format.fprintf ppf "%a (%d)" pp_address address length
  | Slice_value { elements = Text_units units; length; _ } ->
      Format.fprintf ppf "%a (%d)" pp_units units length

and pp_units ppf units =
  let pp_sep ppf () = Format.pp_print_string ppf " " in
  Format.fprintf ppf "text[%a]"
    (Format.pp_print_list ~pp_sep Format.pp_print_int)
    (Iarray.to_list units)

and pp_braced ppf values =
  let pp_sep ppf () = Format.pp_print_string ppf ", " in
  Format.fprintf ppf "{%a}" (Format.pp_print_list ~pp_sep pp_constant) values

and pp_address ppf { variable; path } =
  let pp_step ppf : Typed.step -> unit = function
    | To_member member -> pp_member ppf member
    | To_element index -> Format.fprintf ppf "[%d]" index
    | As ty -> Format.fprintf ppf ".as(%a)" Ty.pp_slot ty
  in
  Format.fprintf ppf "&%a%a" Symbol.pp variable
    (Format.pp_print_list ~pp_sep:(fun _ () -> ()) pp_step)
    path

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

let%expect_test "character constants with a prefix" =
  show
    {|char8_t a = u8'a'; char8_t b = u8'\xff'; char16_t c = u'é';
      char32_t d = U'😀'; wchar_t e = L'é'; char16_t f = u'\xD800';|};
  [%expect
    {|
    a#0 = 97
    b#1 = 255
    c#2 = 233
    d#3 = 128512
    e#4 = 233
    f#5 = 55296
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

let%expect_test "an operand with an error is reported once" =
  show "int a = missing + 1 * (missing - 2); bool b = -(1 + true);";
  [%expect
    {|
    error 8..15: cannot find `missing` in this scope
    error 23..30: cannot find `missing` in this scope
    b#1 = true
    |}]

let%expect_test "structs and addresses" =
  show
    "type P = struct { int x; int y; }; type L = struct { P from; P*? to; }; P \
     a = { .y = 2, .x = 1 }; L b = { { 1, 2 }, &a }; L c = { { 0, 0 }, nullptr \
     }; int* d = &b.from.y; void* e = &(*&a).x; P*? f = nullptr; bool h = !&a; \
     L i = { .to = &c.from, .from = (P){ 3, 4 } };";
  [%expect
    {|
    a#2 = {1, 2}
    b#3 = {{1, 2}, &a#2}
    c#4 = {{0, 0}, null}
    d#5 = &b#3.from.y
    e#6 = &a#2.x.as(void)
    f#7 = null
    h#8 = false
    i#9 = {{3, 4}, &c#4.from}
    |}]

let%expect_test "arrays and slices" =
  show
    "int[*] a = { 1, 2, 3 }; int[2][2] b = { { 1, 2 }, {} }; bool[4] c = {}; \
     int[] d = a; int[] e = a[1..]; int[] f = b[1][..1]; int[] g = { 4, 5 }; \
     int[] h = {}; int* i = &b[1][0]; type P = struct { int[2] xs; }; P[2] j = \
     { { { 1, 2 } }, { {} } }; int[] k = j[1].xs; int*?[2] l = {}; int[1 + 2 * \
     3] m = {}; int[a[0]] n = {};";
  [%expect
    {|
    error 307..308: attempt to use a non-constant value in the length of an array
    a#0 = {1, 2, 3}
    b#1 = {{1, 2}, {}}
    c#2 = {}
    d#3 = &a#0[0] (3)
    e#4 = &a#0[1] (2)
    f#5 = &b#1[1][0] (1)
    g#6 = {4, 5} (2)
    h#7 = {} (0)
    i#8 = &b#1[1][0]
    j#10 = {{{1, 2}}, {{}}}
    k#11 = &j#10[1].xs[0] (2)
    l#12 = {}
    m#13 = {}
    |}]

let%expect_test "string literals" =
  show
    {|const char[] a = "hi" "!"; const char* b = c"a\0b"; const char[] c = "";
      const char16_t[] d = u"\U0001F600"; const char32_t[] e = U"\x7fffffff";
      const char8_t[] f = u8"é"; const wchar_t[] g = L"a"; int h = '\x41';
      const char*? i = c"x"; bool j = !c"x"; const char[2][] k = { "a", "b" };|};
  [%expect
    {|
    a#0 = text[104 105 33] (3)
    b#1 = text[97 0 98]
    c#2 = text[] (0)
    d#3 = text[55357 56832] (2)
    e#4 = text[2147483647] (1)
    f#5 = text[195 169] (2)
    g#6 = text[97] (1)
    h#7 = 65
    i#8 = text[120]
    j#9 = false
    k#10 = {text[97] (1), text[98] (1)}
    |}]
