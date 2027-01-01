open Test_fixture

(* Answers that are made up: each question is answered by where [answer_of]
   says, by the word at the question, so the checks can be tried without a
   compiler. *)
let is_word = function 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false

let word_at text offset =
  let start = Source.Offset.to_int offset in
  let rec stop i =
    if i < String.length text && is_word text.[i] then stop (i + 1) else i
  in
  String.sub text start (stop start - start)

(* The [nth] place of the whole word [word] in [text]. *)
let place path text word ~nth : Name_checks.place =
  let rec find from left =
    let is_word_at =
      String.equal (String.sub text from (String.length word)) word
      && (from = 0 || not (is_word text.[from - 1]))
      && not (is_word text.[from + String.length word])
    in
    match (is_word_at, left) with
    | true, 0 -> from
    | true, _ -> find (from + 1) (left - 1)
    | false, _ -> find (from + 1) left
  in
  let start = Source.Offset.of_int (find 0 nth) in
  {
    path = Path.of_string path;
    span = Source.Span.make start (Source.Offset.add start (String.length word));
  }

let check ?(diagnostics = []) fixture queries =
  let fixture = Fixture.parse fixture in
  let text_of (question : Name_checks.question) =
    (List.find
       (fun (file : Fixture.file) -> Path.equal file.path question.path)
       fixture.files)
      .text
  in
  let word question = word_at (text_of question) question.offset in
  try Name_checks.check fixture ~diagnostics (queries ~word ~text_of)
  with Failure message | Invalid_argument message -> print_endline message

let text = {|int twice(int n) {
    return n + n;
}
|}

(* The definition of [n] is its first place, and that of [twice] its only one.
   The highlights of each are all its places. *)
let answers ~word ~text_of : Name_checks.query list =
  let at question w nth = place "main.clm" (text_of question) w ~nth in
  [
    Targets
      ( Definition,
        fun question ->
          match word question with
          | "n" -> [ at question "n" 0 ]
          | "twice" -> [ at question "twice" 0 ]
          | _ -> [] );
    Highlights
      (fun question ->
        match word question with
        | "n" -> [ at question "n" 0; at question "n" 1; at question "n" 2 ]
        | "twice" -> [ at question "twice" 0 ]
        | _ -> []);
  ]

let%expect_test "answers that are those of the fixture" =
  check
    {|int twice(int n) {
//  ^^^^^ twice def
//            ^ n def
    return n + n;
//         ^ n
//             ^ n
}
|}
    answers;
  [%expect {| |}]

let%expect_test
    "a fixture with its questions only, and then as the answers have it" =
  check {|int twice(int n) {
    return n + n;
//         ^ n
}
|} answers;
  [%expect
    {|
    The fixture as written:
    int twice(int n) {
        return n + n;
    //         ^ n
    }

    and as the answers have it:
    int twice(int n) {
    //            ^ n def
        return n + n;
    //         ^ n
    //             ^ n
    }

    the answers are not those of the fixture
    |}]

let%expect_test "questions of one tag that get two answers" =
  check
    {|int twice(int n) {
//  ^^^^^ name
//            ^ name
    return n + n;
}
|}
    answers;
  [%expect
    {|
    The fixture as written:
    int twice(int n) {
    //  ^^^^^ name
    //            ^ name
        return n + n;
    }

    and as the answers have it:
    int twice(int n) {
    //  ^^^^^ name def
    //            ^ name.2 def
        return n + n;
    //         ^ name.2
    //             ^ name.2
    }

    the answers are not those of the fixture
    |}]

let%expect_test
    "a place that is no name, and the references without the declarations" =
  let answers ~word ~text_of : Name_checks.query list =
    let at question w nth = place "main.clm" (text_of question) w ~nth in
    let names question =
      match word question with
      | "n" | "" -> [ at question "n" 0; at question "n" 1; at question "n" 2 ]
      | _ -> []
    in
    [
      References
        {
          including_declarations = names;
          excluding_declarations = (fun question -> List.tl (names question));
        };
    ]
  in
  check
    {|int twice(int n) {
//            ^ n def
    return n + n;
//         ^ n
//            | n
//             ^ n
}
|}
    answers;
  [%expect {| |}]

let%expect_test "the summaries, the same at each question of a tag, and not" =
  let answers ~word ~text_of:_ : Name_checks.query list =
    [
      Summaries
        (fun question ->
          match word question with
          | "n" -> Some "int n"
          | "twice" -> Some "int twice(int)"
          | _ -> None);
    ]
  in
  check
    {|int twice(int n) {
//  ^^^^^ twice
//            ^ n
    return n + n;
//  ^^^^^^ n
//         ^ n
}
|}
    answers;
  [%expect
    {|
    twice: int twice(int)
    n, which differs:
    int twice(int n) {
    //            ^ int n
        return n + n;
    //  ^^^^^^ nothing
    //         ^ int n
    |}]

let%expect_test "a diagnostic that the fixture has, and one that it has not" =
  let diagnostic word nth message : Name_checks.diagnostic =
    { place = place "main.clm" text word ~nth; severity = Error; message }
  in
  let fixture =
    {|int twice(int n) {
    return n + n;
//         ^ error: a mistake
}
|}
  in
  check
    ~diagnostics:[ diagnostic "n" 1 "a mistake" ]
    fixture
    (fun ~word:_ ~text_of:_ -> []);
  check
    ~diagnostics:
      [ diagnostic "n" 1 "a mistake"; diagnostic "twice" 0 "another" ]
    fixture
    (fun ~word:_ ~text_of:_ -> []);
  [%expect
    {|
    The fixture as written:
    int twice(int n) {
        return n + n;
    //         ^ error: a mistake
    }

    and as the answers have it:
    int twice(int n) {
    //  ^^^^^ error: another
        return n + n;
    //         ^ error: a mistake
    }

    the answers are not those of the fixture
    |}]

let%expect_test "a word that only the names of a file can check" =
  check
    {|int twice(int n) {
//            ^ n local def
    return n + n;
}
|}
    answers;
  [%expect {| main.clm: `local` is a word of Occurrence_checks |}]

let%expect_test "the name at a question, or the one that ends there" =
  (* The made-up name at a place is the word that starts there, or else the
     one that ends there. *)
  let answers ~word:_ ~text_of : Name_checks.query list =
    [
      Name_at
        (fun question ->
          let text = text_of question in
          let rec start i =
            if i > 0 && is_word text.[i - 1] then start (i - 1) else i
          in
          let first = start (Source.Offset.to_int question.offset) in
          match word_at text (Source.Offset.of_int first) with
          | "" -> None
          | word ->
              Some
                {
                  path = question.path;
                  span =
                    Source.Span.make
                      (Source.Offset.of_int first)
                      (Source.Offset.of_int (first + String.length word));
                });
    ]
  in
  check
    {|int twice(int n) {
//            ^ n
//             | n
//               | brace
    return n + n;
}
|}
    answers;
  check {|int twice(int n) {
//            ^ n
//             | after
}
|}
    answers;
  [%expect
    {|
    The fixture as written:
    int twice(int n) {
    //            ^ n
    //             | after
    }

    and as the answers have it:
    int twice(int n) {
    //            ^ after/n
    //             | after
    }

    the answers are not those of the fixture
    |}]
