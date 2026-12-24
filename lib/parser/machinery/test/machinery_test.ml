open Machinery

let state src = make (Lexer.run src).tokens

(* Close the tree and print it, the next token and every diagnostic. *)
let show st m =
  finish st m Cst.File;
  print_string (Cst.Dump.to_string (build st));
  print_endline ("next: " ^ describe (nth st 0));
  List.iter
    (fun d -> print_endline (Source.Diagnostic.to_string d))
    (diagnostics st)

let name st =
  let m = open_ st in
  advance st;
  finish st m Cst.Path

let%expect_test "an attempt that returns None leaves nothing" =
  let st = state "a b c" in
  let m = open_ st in
  let result =
    attempt st (fun () ->
        name st;
        name st;
        None)
  in
  print_endline (if Option.is_none result then "rolled back" else "kept");
  show st m;
  [%expect {|
    rolled back
    File
    next: `a`
    |}]

let%expect_test "an attempt that reports an error leaves nothing" =
  let st = state "a b c" in
  let m = open_ st in
  let result =
    attempt st (fun () ->
        name st;
        expected st "a comma";
        print_endline "not reached";
        Some ())
  in
  print_endline (if Option.is_none result then "rolled back" else "kept");
  show st m;
  [%expect {|
    rolled back
    File
    next: `a`
    |}]

let%expect_test "an attempt that succeeds keeps what it read" =
  let st = state "a b c" in
  let m = open_ st in
  ignore
    (attempt st (fun () ->
         name st;
         Some ()));
  show st m;
  [%expect {|
    File
      Path 'a'
    next: `b`
    |}]

let%expect_test "what came before an attempt stays" =
  let st = state "a b c" in
  let m = open_ st in
  name st;
  expected st "a comma";
  ignore
    (attempt st (fun () ->
         name st;
         None));
  show st m;
  [%expect
    {|
    File
      Path 'a'
    next: `b`
    error 2..3: expected a comma, found `b`
    |}]

let%expect_test "after commit an error is reported and the attempt goes on" =
  let st = state "a b c" in
  let m = open_ st in
  ignore
    (attempt st (fun () ->
         name st;
         commit st;
         expected st "a comma";
         name st;
         Some ()));
  show st m;
  [%expect
    {|
    File
      Path 'a'
      Path 'b'
    next: `c`
    error 2..3: expected a comma, found `b`
    |}]

let%expect_test "a committed attempt that returns None is still rolled back" =
  let st = state "a b c" in
  let m = open_ st in
  ignore
    (attempt st (fun () ->
         name st;
         commit st;
         expected st "a comma";
         None));
  show st m;
  [%expect {|
    File
    next: `a`
    |}]

let%expect_test "commit does not reach out of a shield" =
  let st = state "a b c" in
  let m = open_ st in
  ignore
    (attempt st (fun () ->
         name st;
         shield st (fun () -> commit st);
         expected st "a comma";
         Some ()));
  show st m;
  [%expect {|
    File
    next: `a`
    |}]

let%expect_test "an inner attempt fails alone" =
  let st = state "a b c" in
  let m = open_ st in
  ignore
    (attempt st (fun () ->
         name st;
         ignore
           (attempt st (fun () ->
                name st;
                expected st "a comma";
                Some ()));
         Some ()));
  show st m;
  [%expect {|
    File
      Path 'a'
    next: `b`
    |}]

let%expect_test "an inner commit ends with the inner attempt" =
  let st = state "a b c" in
  let m = open_ st in
  ignore
    (attempt st (fun () ->
         ignore
           (attempt st (fun () ->
                name st;
                commit st;
                Some ()));
         expected st "a comma";
         Some ()));
  show st m;
  [%expect {|
    File
    next: `a`
    |}]

let%expect_test "rollback restores a checkpoint" =
  let st = state "a b c" in
  let m = open_ st in
  name st;
  let cp = checkpoint st in
  name st;
  expected st "a comma";
  rollback st cp;
  show st m;
  [%expect {|
    File
      Path 'a'
    next: `b`
    |}]

let%expect_test "commit in an inner attempt goes back to the outer one" =
  let st = state "a b c" in
  let m = open_ st in
  ignore
    (attempt st (fun () ->
         name st;
         ignore
           (attempt st (fun () ->
                name st;
                commit st;
                expected st "a comma";
                Some ()));
         Some ()));
  show st m;
  [%expect {|
    File
      Path 'a'
    next: `b`
    |}]

(* How many more times the next token can be looked at. *)
let looks_left st =
  let rec go n =
    match nth st 0 with _ -> go (n + 1) | exception Stuck _ -> n
  in
  go 0

let two_levels st f =
  let level f = nested st ~too_deep:(fun () -> None) f in
  level (fun () -> level f)

(* Leaving a level of nesting refills the fuel only below the level a token
   was last consumed at, and an attempt that is rolled back consumed none. *)
let%expect_test "a rolled-back attempt leaves the fuel as it was" =
  let looks_after ~attempted =
    let st = state "a b c" in
    ignore (nth st 0);
    if attempted then
      ignore
        (attempt st (fun () ->
             two_levels st (fun () ->
                 advance st;
                 None)));
    nested st ~too_deep:ignore ignore;
    looks_left st
  in
  Printf.printf "%d %d\n"
    (looks_after ~attempted:false)
    (looks_after ~attempted:true);
  [%expect {| 255 255 |}]
