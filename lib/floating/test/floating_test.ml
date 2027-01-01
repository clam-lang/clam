let show ty text =
  Format.printf "%s: %a@." text Floating.pp_value (Floating.of_literal ty text)

let%expect_test "a literal is rounded once" =
  (* Halfway between two floats, and just above and below. The nearest double of
     all three is the one halfway. *)
  List.iter (show Float)
    [
      "1.000000059604644775390625";
      "1.00000005960464477539062501";
      "1.000000178813934326171875";
      "1.00000017881393432617187499";
      "0x1.000001p0";
      "0x1.00000100000000001p0";
      "0x1.000003p0";
      "0x1.000002fffffffffffp0";
    ];
  [%expect
    {|
    1.000000059604644775390625: 0x1p+0
    1.00000005960464477539062501: 0x1.000002p+0
    1.000000178813934326171875: 0x1.000004p+0
    1.00000017881393432617187499: 0x1.000002p+0
    0x1.000001p0: 0x1p+0
    0x1.00000100000000001p0: 0x1.000002p+0
    0x1.000003p0: 0x1.000004p+0
    0x1.000002fffffffffffp0: 0x1.000002p+0
    |}]

let%expect_test "the ends of the types" =
  List.iter (show Float)
    [
      "3.4028235e38";
      "3.4028236e38";
      "1e39";
      "1e999999999";
      "1.4e-45";
      "7e-46";
      "7.1e-46";
      "1e-999999999";
      "0.0";
      "0e999999999";
    ];
  List.iter (show Double)
    [ "1.7976931348623157e308"; "1e309"; "4.9e-324"; "2e-324"; ".5"; "5." ];
  [%expect
    {|
    3.4028235e38: 0x1.fffffep+127
    3.4028236e38: infinity
    1e39: infinity
    1e999999999: infinity
    1.4e-45: 0x1p-149
    7e-46: 0x0p+0
    7.1e-46: 0x1p-149
    1e-999999999: 0x0p+0
    0.0: 0x0p+0
    0e999999999: 0x0p+0
    1.7976931348623157e308: 0x1.fffffffffffffp+1023
    1e309: infinity
    4.9e-324: 0x1p-1074
    2e-324: 0x0p+0
    .5: 0x1p-1
    5.: 0x1.4p+2
    |}]

let%expect_test "integers a type has" =
  List.iter
    (fun text ->
      let value = Z.of_string text in
      Format.printf "%s: %b %b@." text (Floating.has Float value)
        (Floating.has Double value))
    [
      "0";
      "-1";
      "16777216";
      "16777217";
      "16777218";
      "9007199254740992";
      "9007199254740993";
      "18446744073709551615";
      "18446744073709551616";
    ];
  [%expect
    {|
    0: true true
    -1: true true
    16777216: true true
    16777217: false true
    16777218: true true
    9007199254740992: true true
    9007199254740993: false false
    18446744073709551615: false false
    18446744073709551616: true true
    |}]

let%expect_test "every `long double`" =
  let formats : (string * Floating.extended) list =
    [
      ("double", Same_as_double);
      ("80 bits", Extended_80);
      ("quadruple", Quadruple);
    ]
  in
  let show_all text =
    Format.printf "%s@." text;
    formats
    |> List.iter (fun (name, extended) ->
        Format.printf "  %s: %a@." name Floating.pp_value
          (Floating.of_literal (Long_double extended) text))
  in
  List.iter show_all
    [
      "0.1";
      "1.18973149535723176502126385303097021e+4932";
      "1.18973149535723176508575932662800702e+4932";
      "1.2e4932";
      "3.64519953188247460252840593361941982e-4951";
      "6.47517511943802511092443895822764655e-4966";
      "1e-4966";
      "0x1.00000000000000018p0";
    ];
  [%expect
    {|
    0.1
      double: 0x1.999999999999ap-4
      80 bits: 0x1.999999999999999ap-4
      quadruple: 0x1.999999999999999999999999999ap-4
    1.18973149535723176502126385303097021e+4932
      double: infinity
      80 bits: 0x1.fffffffffffffffep+16383
      quadruple: 0x1.fffffffffffffffep+16383
    1.18973149535723176508575932662800702e+4932
      double: infinity
      80 bits: infinity
      quadruple: 0x1.ffffffffffffffffffffffffffffp+16383
    1.2e4932
      double: infinity
      80 bits: infinity
      quadruple: infinity
    3.64519953188247460252840593361941982e-4951
      double: 0x0p+0
      80 bits: 0x1p-16445
      quadruple: 0x1p-16445
    6.47517511943802511092443895822764655e-4966
      double: 0x0p+0
      80 bits: 0x0p+0
      quadruple: 0x1p-16494
    1e-4966
      double: 0x0p+0
      80 bits: 0x0p+0
      quadruple: 0x0p+0
    0x1.00000000000000018p0
      double: 0x1p+0
      80 bits: 0x1.0000000000000002p+0
      quadruple: 0x1.00000000000000018p+0
    |}]

let%expect_test "arithmetic rounds once" =
  let show ty op a b =
    let value text =
      if String.starts_with ~prefix:"-" text then
        Floating.negate (Floating.of_literal ty (String.drop 1 text))
      else Floating.of_literal ty text
    in
    Format.printf "%s %s %s = %a@." a
      (Floating.operator_text op)
      b Floating.pp_value
      (Floating.apply ty op (value a) (value b))
  in
  let x87 : Floating.t = Long_double Extended_80 in
  show x87 Div "1" "3";
  show x87 Add "0x1p64" "1";
  show x87 Add "0x1p64" "3";
  show x87 Sub "1" "1";
  show Double Add "-0.0" "-0.0";
  show Double Add "-0.0" "0.0";
  show Double Mul "-1" "0.0";
  show Double Div "1" "-0.0";
  show Double Div "0.0" "0.0";
  show Double Sub "1e999" "1e999";
  show Double Mul "1e999" "0";
  show Double Div "-1" "1e999";
  show Double Mul "1e-200" "1e-200";
  show Double Mul "1e200" "-1e200";
  let nan = Floating.(apply Double Div zero zero) in
  Format.printf "-(0.0 / 0.0) = %a@." Floating.pp_value (Floating.negate nan);
  [%expect
    {|
    1 / 3 = 0x1.5555555555555556p-2
    0x1p64 + 1 = 0x1p+64
    0x1p64 + 3 = 0x1.0000000000000004p+64
    1 - 1 = 0x0p+0
    -0.0 + -0.0 = -0x0p+0
    -0.0 + 0.0 = 0x0p+0
    -1 * 0.0 = -0x0p+0
    1 / -0.0 = -infinity
    0.0 / 0.0 = nan
    1e999 - 1e999 = nan
    1e999 * 0 = nan
    -1 / 1e999 = -0x0p+0
    1e-200 * 1e-200 = 0x0p+0
    1e200 * -1e200 = -infinity
    -(0.0 / 0.0) = -nan
    |}]
