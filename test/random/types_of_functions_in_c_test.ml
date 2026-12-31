(* Functions of two files, whose parameters are pointers and what has pointers in it:

     // lib.clmi
     type Total;
     int f0(int*? p0, Total*[2] p1);
     int(int*?, Total*[2])* get_f0();
     Total* call_m0(Total*(Total*, int)* f, Total* p0, int p1);

   `lib.clm` knows that a `Total` is an `int`, or a struct, and writes one or the
   other, but `main.clm` does not. So the two files know different types for one
   function. Each function is called by its name, through a pointer that is made in
   its own file, and through one that is made in the other:

     lib::f0(&v1, t2)    own(&v3, t4)    made(nullptr, t5)    lib::call_m0(m0, t6, 4)

   What each call gives is worked out here, and compared with what the program
   prints. The C files have to declare each function with the same type. *)

open Choice

type kind =
  | Int
  | Pointer
  | Const_pointer
  | Volatile_pointer
  | Pointer_to_pointer
  | Optional
  | Array_of_pointers
  | Array_of_const_pointers
  | Slice
  | Point
  | Pointer_to_point
  | Pointer_to_array
  | Total
  | Array_of_totals
  | Function
  | Function_of_total
  | Array_of_functions

let kinds =
  [
    Int;
    Pointer;
    Const_pointer;
    Volatile_pointer;
    Pointer_to_pointer;
    Optional;
    Array_of_pointers;
    Array_of_const_pointers;
    Slice;
    Point;
    Pointer_to_point;
    Pointer_to_array;
    Total;
    Array_of_totals;
    Function;
    Function_of_total;
    Array_of_functions;
  ]

type file = Lib_interface | Lib | Main

(* What a program is made with. [fresh] is a new number for the name of a local. *)
type context = {
  random : Random.State.t;
  total_is_struct : bool;
  fresh : unit -> int;
}

let in_lib file name =
  match file with Lib_interface | Lib -> name | Main -> "lib::" ^ name

let total { random; total_is_struct; _ } = function
  | Lib when (not total_is_struct) && happens random ~percent:50 -> "int"
  | (Lib_interface | Lib | Main) as file -> in_lib file "Total"

let ty context file = function
  | Int -> "int"
  | Pointer -> "int*"
  | Const_pointer -> "const int*"
  | Volatile_pointer -> "volatile int*"
  | Pointer_to_pointer -> "int**"
  | Optional -> "int*?"
  | Array_of_pointers -> "int*[2]"
  | Array_of_const_pointers -> "const int*[2]"
  | Slice -> "int*[]"
  | Point -> in_lib file "Point"
  | Pointer_to_point -> in_lib file "Point*"
  | Pointer_to_array -> "int[4]*"
  | Total -> total context file ^ "*"
  | Array_of_totals -> total context file ^ "*[2]"
  | Function -> "int(int*)*"
  | Function_of_total -> Format.asprintf "int(%s*)*" (total context file)
  | Array_of_functions -> "int(int*)*[2]"

(* An `int` that is made from all that the variable [x] of the kind leads to. *)
let value file x = function
  | Int -> x
  | Pointer | Const_pointer | Volatile_pointer -> "*" ^ x
  | Pointer_to_pointer -> "**" ^ x
  | Optional -> Format.asprintf "(%s == nullptr ? 7 : *%s)" x x
  | Array_of_pointers | Array_of_const_pointers ->
      Format.asprintf "*%s[0] + *%s[1]" x x
  | Slice -> Format.asprintf "*%s[0] + *%s[2]" x x
  | Point | Pointer_to_point -> Format.asprintf "%s.x + *%s.where" x x
  | Pointer_to_array -> Format.asprintf "(*%s)[1] + (*%s)[3]" x x
  | Total -> Format.asprintf "%s(%s)" (in_lib file "get") x
  | Array_of_totals ->
      let get = in_lib file "get" in
      Format.asprintf "%s(%s[0]) + %s(%s[1])" get x get x
  | Function -> x ^ "(&seed)"
  | Function_of_total -> Format.asprintf "%s(%s(0))" x (in_lib file "total_at")
  | Array_of_functions -> Format.asprintf "%s[0](&seed) + %s[1](&seed)" x x

(* The [i]th of the four totals of `lib` is this. *)
let total_at i = 11 + i

(* Functions, and what they give for `&seed`, where `seed` is 3. *)
let functions = [ ("inc", 4); ("dbl", 6); ("lib::neg", -3) ]

(* The same for the first of the totals. *)
let functions_of_total =
  [
    ("lib::get", total_at 0);
    ("lib::get_twice", 2 * total_at 0);
    ("lib::reader()", total_at 0 + 100);
  ]

(* What `main` passes: the statements that come first, the expression, and the
   [value] of it. *)
type argument = { before : string list; text : string; value : int }

let argument { random; fresh; total_is_struct = _ } kind =
  let k = fresh () in
  let small () = 1 + below random 9 in
  let a = small () in
  let b = small () in
  let line format = Format.asprintf format in
  let int_a = line "int a%d = %d;" k a and int_b = line "int b%d = %d;" k b in
  match kind with
  | Int -> { before = []; text = string_of_int a; value = a }
  | Optional when happens random ~percent:40 ->
      { before = []; text = "nullptr"; value = 7 }
  | Pointer | Const_pointer | Volatile_pointer | Optional ->
      { before = [ int_a ]; text = line "&a%d" k; value = a }
  | Pointer_to_pointer ->
      let before = [ int_a; line "int* p%d = &a%d;" k k ] in
      { before; text = line "&p%d" k; value = a }
  | (Array_of_pointers | Array_of_const_pointers) as kind ->
      let const = if kind = Array_of_pointers then "" else "const " in
      let array = line "%sint*[2] r%d = { &a%d, &b%d };" const k k k in
      { before = [ int_a; int_b; array ]; text = line "r%d" k; value = a + b }
  | Slice ->
      let array = line "int*[3] r%d = { &a%d, &a%d, &b%d };" k k k k in
      { before = [ int_a; int_b; array ]; text = line "r%d" k; value = a + b }
  | (Point | Pointer_to_point) as kind ->
      let point = line "lib::Point q%d = { %d, &a%d };" k b k in
      let address = if kind = Point then "" else "&" in
      {
        before = [ int_a; point ];
        text = line "%sq%d" address k;
        value = a + b;
      }
  | Pointer_to_array ->
      let array = line "int[4] x%d = { 0, %d, 0, %d };" k a b in
      { before = [ array ]; text = line "&x%d" k; value = a + b }
  | Total ->
      let i = below random 4 in
      { before = []; text = line "lib::total_at(%d)" i; value = total_at i }
  | Array_of_totals ->
      let i = below random 4 in
      let j = below random 4 in
      let array =
        line "lib::Total*[2] t%d = { lib::total_at(%d), lib::total_at(%d) };" k
          i j
      in
      {
        before = [ array ];
        text = line "t%d" k;
        value = total_at i + total_at j;
      }
  | Function ->
      let text, value = one_of random functions in
      { before = []; text; value }
  | Function_of_total ->
      let text, value = one_of random functions_of_total in
      { before = []; text; value }
  | Array_of_functions ->
      let f, of_f = one_of random functions in
      let g, of_g = one_of random functions in
      let array = line "int(int*)*[2] h%d = { %s, %s };" k f g in
      { before = [ array ]; text = line "h%d" k; value = of_f + of_g }

(* A function gives its first parameter back, or an `int` made from them all. *)
type result = First_parameter | Sum

type function_ = {
  name : string;
  first : kind;
  others : kind list;
  result : result;
}

let params { first; others; _ } = first :: others

let function_ { random; _ } name =
  let first = one_of random kinds in
  let others = List.init (below random 5) (fun _ -> one_of random kinds) in
  let result = if happens random ~percent:40 then First_parameter else Sum in
  { name; first; others; result }

let result_ty context file { first; result; _ } =
  match result with First_parameter -> ty context file first | Sum -> "int"

let declared_params context file f =
  params f
  |> List.mapi (fun i kind -> Format.asprintf "%s p%d" (ty context file kind) i)
  |> String.concat ", "

let pointer_ty context file f =
  let params = params f |> List.map (ty context file) |> String.concat ", " in
  Format.asprintf "%s(%s)*" (result_ty context file f) params

let definition ({ random; _ } as context) file f =
  (* The address of a parameter is one of its real type. *)
  let assigned i = function
    | Pointer when happens random ~percent:50 ->
        Format.asprintf "    int** again%d = &p%d;\n    p%d = *again%d;\n" i i i
          i
    | _ -> ""
  in
  let added i kind =
    Format.asprintf "    sum = sum + (%s) * %d;\n"
      (value file (Format.asprintf "p%d" i) kind)
      (i + 1)
  in
  let assignments = params f |> List.mapi assigned |> String.concat "" in
  let body =
    match f.result with
    | First_parameter -> "    return p0;\n"
    | Sum ->
        "    int sum = 0;\n"
        ^ (params f |> List.mapi added |> String.concat "")
        ^ "    return sum;\n"
  in
  Format.asprintf "%s %s(%s) {\n%s%s}\n" (result_ty context file f) f.name
    (declared_params context file f)
    assignments body

type call = { text : string; printed : int }

(* One call of [f] in a block of its own. [callee] is the text of the call with the
   arguments, and what comes before it. *)
let call context f ~callee =
  let arguments = List.map (argument context) (params f) in
  let texts = List.map (fun ({ text; _ } : argument) -> text) arguments in
  let before, called = callee (String.concat ", " texts) in
  let lines =
    List.concat_map (fun { before; _ } -> before) arguments
    @ before
    @ [ Format.asprintf "auto got = %s;" called ]
  in
  let shown =
    match f.result with
    | First_parameter -> value Main "got" f.first
    | Sum -> "got"
  in
  let printed =
    match (f.result, arguments) with
    | First_parameter, first :: _ -> first.value
    | First_parameter, [] -> failwith "a function with no parameter"
    | Sum, arguments ->
        List.mapi (fun i { value; _ } -> value * (i + 1)) arguments
        |> List.fold ~init:0 ( + )
  in
  let text =
    Format.asprintf "    {\n%s        stdio::printf(c\"%%d\\n\", %s);\n    }\n"
      (List.map (Format.asprintf "        %s\n") lines |> String.concat "")
      shown
  in
  { text; printed }

let calls_of_lib context ({ name; _ } as f) =
  let direct =
    call context f ~callee:(fun a -> ([], Format.asprintf "lib::%s(%s)" name a))
  in
  let made =
    call context f ~callee:(fun a ->
        ( [ Format.asprintf "auto made = lib::get_%s();" name ],
          Format.asprintf "made(%s)" a ))
  in
  let own =
    call context f ~callee:(fun a ->
        ( [ Format.asprintf "auto own = lib::%s;" name ],
          Format.asprintf "own(%s)" a ))
  in
  [ direct; made; own ]

let calls_of_main context ({ name; _ } as f) =
  let direct =
    call context f ~callee:(fun a -> ([], Format.asprintf "%s(%s)" name a))
  in
  let given =
    call context f ~callee:(fun a ->
        ([], Format.asprintf "lib::call_%s(%s, %s)" name name a))
  in
  let own =
    call context f ~callee:(fun a ->
        ([ Format.asprintf "auto own = %s;" name ], Format.asprintf "own(%s)" a))
  in
  [ direct; given; own ]

(* {1 The files} *)

let get_head context file f =
  Format.asprintf "%s get_%s()" (pointer_ty context file f) f.name

let call_head context file f =
  Format.asprintf "%s call_%s(%s f, %s)" (result_ty context file f) f.name
    (pointer_ty context file f)
    (declared_params context file f)

let interface context ~of_lib ~of_main =
  let declared f =
    Format.asprintf "%s %s(%s);\n%s;\n"
      (result_ty context Lib_interface f)
      f.name
      (declared_params context Lib_interface f)
      (get_head context Lib_interface f)
  in
  let called f = call_head context Lib_interface f ^ ";\n" in
  {|type Total;
type Point = struct {
    int x;
    int* where;
};
Total* total_at(int i);
int get(Total* total);
int get_twice(Total* total);
int(Total*)* reader();
int neg(int* n);
|}
  ^ String.concat "" (List.map declared of_lib @ List.map called of_main)

let definitions context ~of_lib ~of_main =
  let ty, read, totals =
    if context.total_is_struct then
      ("struct { int n; }", "total.n", "{ { 11 }, { 12 }, { 13 }, { 14 } }")
    else ("int", "*total", "{ 11, 12, 13, 14 }")
  in
  let defined f =
    let definition = definition context Lib f in
    Format.asprintf "%s%s {\n    return %s;\n}\n" definition
      (get_head context Lib f) f.name
  in
  let called f =
    let arguments = List.mapi (fun i _ -> Format.asprintf "p%d" i) (params f) in
    Format.asprintf "%s {\n    return f(%s);\n}\n" (call_head context Lib f)
      (String.concat ", " arguments)
  in
  Format.asprintf
    {|type Total = %s;
Total[4] totals = %s;
int seed = 3;
Total* total_at(int i) {
    return &totals[i];
}
int get(Total* total) {
    return %s;
}
int get_twice(Total* total) {
    return %s * 2;
}
int read(Total* total) {
    return %s + 100;
}
int(Total*)* reader() {
    return read;
}
int neg(int* n) {
    return 0 - *n;
}
|}
    ty totals read read read
  ^ String.concat "" (List.map defined of_lib @ List.map called of_main)

let main context ~of_main calls =
  Format.asprintf
    {|module lib = #include "lib";
module stdio = #include "<stdio.h>";
int seed = 3;
int inc(int* n) {
    return *n + 1;
}
int dbl(int* n) {
    return *n * 2;
}
%sint main() {
%s    return 0;
}
|}
    (List.map (definition context Main) of_main |> String.concat "")
    (List.map (fun ({ text; _ } : call) -> text) calls |> String.concat "")

type program = { sources : (string * string) list; expected : string list }

let program seed =
  let random = Random.State.make [| seed |] in
  let last = ref 0 in
  let fresh () =
    incr last;
    !last
  in
  let total_is_struct = happens random ~percent:40 in
  let context = { random; total_is_struct; fresh } in
  let functions prefix =
    List.init
      (2 + below random 4)
      (fun i -> function_ context (Format.asprintf "%s%d" prefix i))
  in
  let of_lib = functions "f" in
  let of_main = functions "m" in
  let calls =
    List.concat_map (calls_of_lib context) of_lib
    @ List.concat_map (calls_of_main context) of_main
  in
  {
    sources =
      [
        ("lib.clmi", interface context ~of_lib ~of_main);
        ("lib.clm", definitions context ~of_lib ~of_main);
        ("main.clm", main context ~of_main calls);
      ];
    expected = List.map (fun { printed; _ } -> string_of_int printed) calls;
  }

(* {1 The comparison} *)

let mistake { sources; expected } =
  List.iter (fun (name, text) -> Checked.write name text) sources;
  match Checked.compile ~root:"main.clm" [ "lib.clm" ] with
  | Error report -> Some report
  | Ok program -> (
      let c name = Fs.read (Path.of_string name) in
      match C_agreement.disagreements [ c "main.clm.c"; c "lib.clm.c" ] with
      | _ :: _ as lines -> Some (String.concat "\n" lines)
      | [] -> (
          let lines, outcome =
            Process.fold_lines (At program) [] ~init:[] ~f:(fun lines line ->
                line :: lines)
          in
          match outcome with
          | Exited 0 when List.equal String.equal (List.rev lines) expected ->
              None
          | Exited _ | Killed_by _ ->
              Some
                (Format.asprintf "expected %s\nprinted %s"
                   (String.concat " " expected)
                   (String.concat " " (List.rev lines)))))

let%expect_test "two files call each function with one type" =
  let check right seed =
    let program = program seed in
    match mistake program with
    | None -> right + 1
    | Some said ->
        Format.printf "program %d: %s@." seed said;
        List.iter
          (fun (name, text) -> Format.printf "--- %s@.%s" name text)
          program.sources;
        right
  in
  let right =
    Checked.in_new_directory (fun () ->
        List.fold ~init:0 check (List.init 20 Fun.id))
  in
  Format.printf "%d right@." right;
  [%expect {| 20 right |}]
