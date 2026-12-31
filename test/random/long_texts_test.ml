(* Texts around the 4095 characters that a string literal of C can have, and one
   that is much longer. A program adds up the bytes of each, which is compared
   with the sum that is made here:

     printf(c"%u\n", sum(&("ab\0c..."[0]), 4096));  *)

(* A character as it is written in Clam, and its bytes. *)
type unit_ = { written : string; bytes : string }

let same text = { written = text; bytes = text }

let kinds =
  [
    ("letters", [ same "a" ]);
    ( "escapes",
      [
        { written = {|\n|}; bytes = "\n" };
        { written = {|\"|}; bytes = "\"" };
        { written = {|\\|}; bytes = "\\" };
        { written = {|\x7f|}; bytes = "\x7f" };
        { written = {|\377|}; bytes = "\xff" };
        same "7";
      ] );
    ("UTF-8", [ same "é"; same "漢"; same "🎉" ]);
    ("zeros", [ same "ab"; { written = {|\0|}; bytes = "\000" } ]);
  ]

let lengths = [ 4094; 4095; 4096; 4097; 12_000 ]

(* The characters of [units] again and again, for as long as they fit in
   [length] bytes, and then `x`. *)
let rec text_of ~length units = function
  | _ when length = 0 -> []
  | ({ bytes; _ } as unit_) :: rest when String.length bytes <= length ->
      unit_ :: text_of ~length:(length - String.length bytes) units rest
  | _ :: _ -> List.init length (fun _ -> same "x")
  | [] -> text_of ~length units units

let sum bytes =
  String.fold_left
    (fun sum byte -> ((sum * 31) + Char.code byte) land 0xffffffff)
    0 bytes

let program texts =
  let line (_, text) =
    let written = String.concat "" (List.map (fun u -> u.written) text) in
    Format.asprintf {|    print("%s");
    print_c(c"%s");
|} written written
  in
  Format.asprintf
    {|module stdio = #include "<stdio.h>";

unsigned add(unsigned sum, char byte) { return sum * 31u + (unsigned char)byte; }

void print(const char[] text) {
    unsigned sum = 0;
    for (size_t i = 0; i < text.len; i++) { sum = add(sum, text[i]); }
    stdio::printf(c"%%zu %%u ", text.len, sum);
}

void print_c(const char* text) {
    unsigned sum = 0;
    size_t length = 0;
    while (text[length] != '\0') { sum = add(sum, text[length]); length++; }
    stdio::printf(c"%%zu %%u\n", length, sum);
}

int main() {
%s    return 0;
}
|}
    (String.concat "" (List.map line texts))

let expected (_, text) =
  let bytes = String.concat "" (List.map (fun u -> u.bytes) text) in
  let until_zero = List.hd (String.split_on_char '\000' bytes) in
  Format.asprintf "%d %d %d %d" (String.length bytes) (sum bytes)
    (String.length until_zero) (sum until_zero)

let%expect_test "a text has the same bytes, however long it is" =
  let texts =
    List.concat_map
      (fun (kind, units) ->
        List.map
          (fun length ->
            ( Format.asprintf "%s, %d bytes" kind length,
              text_of ~length units units ))
          lengths)
      kinds
  in
  let printed =
    Checked.in_new_directory (fun () ->
        Checked.write "main.clm" (program texts);
        match Checked.compile ~root:"main.clm" [] with
        | Error report -> failwith report
        | Ok program ->
            let lines, _ =
              Process.fold_lines (At program) [] ~init:[] ~f:(fun lines line ->
                  line :: lines)
            in
            List.rev lines)
  in
  List.iter2
    (fun ((name, _) as text) printed ->
      if not (String.equal (expected text) printed) then
        Format.printf "%s: %s, and not %s@." name printed (expected text))
    texts printed;
  (* Counted once, to be printed. *)
  Format.printf "%d texts" ((List.length [@alert "-slow_search"]) printed);
  [%expect {| 20 texts |}]
