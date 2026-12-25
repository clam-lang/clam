let show ty text = Format.printf "%s: %h@." text (Floating.of_literal ty text)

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
    4.9e-324: 0x0.0000000000001p-1022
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
