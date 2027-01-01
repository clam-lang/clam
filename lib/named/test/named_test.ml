(* [Named.of_names] and [Named.at], with the names of

     type Point = struct { int x; int y; };
     int first(Point p) { return p.x; }

   The member `x` is declared at 26..27 and used at 67..68. *)

let body_id =
  Symbol.Body_id.make
    (Symbol.Module_id.built_in "shape")
    (Top_level Implementation) ~start:(Source.Offset.of_int 13)
    ~name:(Some "Point")

let span start stop =
  Source.Span.make (Source.Offset.of_int start) (Source.Offset.of_int stop)

let member index : Named.referent = Member { body_id; index }

let x_declared =
  { Named.span = span 26 27; referent = member 0; site = Declares_here }

let y_declared =
  { Named.span = span 33 34; referent = member 1; site = Declares_here }

let x_used = { Named.span = span 67 68; referent = member 0; site = Uses_here }

let print_at named offset =
  match Named.at named (Source.Offset.of_int offset) with
  | None -> Format.printf "%d: nothing@." offset
  | Some { span; referent = Member { index; _ }; site } ->
      Format.printf "%d: %a, the member %d, %s@." offset Source.Span.pp span
        index
        (match site with Declares_here -> "declared" | Uses_here -> "used")
  | Some { referent = Symbol _ | Module _ | Functor _ | Module_type _; _ } ->
      Format.printf "%d: not a member@." offset

let%expect_test "a name is found at each of its bytes, and not after it" =
  let named = Named.of_names [ x_used; y_declared; x_declared; x_used ] in
  List.iter (print_at named) [ 0; 26; 27; 33; 66; 67; 68 ];
  [%expect
    {|
    0: nothing
    26: 26..27, the member 0, declared
    27: nothing
    33: 33..34, the member 1, declared
    66: nothing
    67: 67..68, the member 0, used
    68: nothing
    |}];
  Named.member_declaration named { body_id; index = 0 }
  |> Option.iter (Format.printf "x is declared at %a@." Source.Span.pp);
  [%expect {| x is declared at 26..27 |}]

let%expect_test "two names at one offset that stand for different things" =
  (match Named.of_names [ x_used; { x_used with referent = member 1 } ] with
  | _ -> print_endline "kept"
  | exception Invalid_argument message -> print_endline message);
  [%expect {| Named.of_names: two referents at 67..68 |}]
