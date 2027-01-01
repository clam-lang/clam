open Test_fixture

(* Made-up names of a file of one function, so that the check can be tried
   without a compiler: `twice` is global, defined where it is, and `n` is the
   local 0, which its parameter defines. *)
let text = {|int twice(int n) {
    return n + n;
}
|}

let span start stop =
  Source.Span.make (Source.Offset.of_int start) (Source.Offset.of_int stop)

let main = Path.of_string "main.clm"

let occurrences : Occurrence_checks.occurrence list =
  [
    {
      span = span 4 9;
      role = Defines;
      moniker = Global [ { path = main; offset = Source.Offset.of_int 4 } ];
      defined_by = None;
    };
    { span = span 14 15; role = Defines; moniker = Local 0; defined_by = None };
    { span = span 30 31; role = Uses; moniker = Local 0; defined_by = None };
    { span = span 34 35; role = Uses; moniker = Local 0; defined_by = None };
  ]

let check ?summary fixture =
  try
    Occurrence_checks.check ?summary (Fixture.parse fixture) ~diagnostics:[]
      [ (main, occurrences) ]
  with
  | Failure message -> print_endline message
  | Invalid_argument message -> print_endline message

let%expect_test "names that are those of the fixture, with their summaries" =
  check
    ~summary:(fun { span; _ } ->
      Some
        (if Source.Offset.to_int span.start = 4 then "int twice(int)"
         else "int n"))
    {|int twice(int n) {
//  ^^^^^ twice def
//            ^ n local def
    return n + n;
//         ^ n
//             ^ n
}
|};
  [%expect {|
    twice: int twice(int)
    n: int n
    |}]

let%expect_test "a fixture with no marks, and then as the answers have it" =
  check text;
  [%expect
    {|
    The fixture as written:
    int twice(int n) {
        return n + n;
    }

    and as the answers have it:
    int twice(int n) {
    //  ^^^^^ twice def
    //            ^ n local def
        return n + n;
    //         ^ n
    //             ^ n
    }

    the answers are not those of the fixture
    |}]

let%expect_test "a tag that two things have, and one that is not local" =
  check
    {|int twice(int n) {
//  ^^^^^ n def
//            ^ n def
    return n + n;
//         ^ n
//             ^ n
}
|};
  [%expect
    {|
    The fixture as written:
    int twice(int n) {
    //  ^^^^^ n def
    //            ^ n def
        return n + n;
    //         ^ n
    //             ^ n
    }

    and as the answers have it:
    int twice(int n) {
    //  ^^^^^ twice def
    //            ^ n local def
        return n + n;
    //         ^ n
    //             ^ n
    }

    the answers are not those of the fixture
    |}]

let%expect_test "a label that says nothing of the names of a file" =
  check {|int twice(int n) {
//  ^^^^^ twice def decl:n
    return n + n;
}
|};
  [%expect {| main.clm: `decl:n` says nothing of occurrences |}]
