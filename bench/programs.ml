type expected = Compiles | Errors of int
type t = { files : (string * string) list; expected : expected }
type construct = { name : string; sizes : int list; program : int -> t }

let repeat n f = String.concat "\n" (List.init n f)
let main ?(others = []) text = ("main.clm", text ^ "\n") :: others
let compiles files = { files; expected = Compiles }

let functions n =
  repeat n @@ fun i ->
  Format.asprintf
    {|int larger_%d(int a, int b) {
    if (a > b) {
        return a;
    }
    return b;
}|}
    i

(* Each local is made from the one before it. *)
let locals n =
  Format.asprintf
    {|int count(int x0) {
%s
    return x%d;
}|}
    (repeat n @@ fun i -> Format.asprintf "    int x%d = x%d + 1;" (i + 1) i)
    n

let enum_values n =
  Format.asprintf {|type Code = enum : int {
%s
};|}
    (repeat n @@ fun i -> Format.asprintf "    CODE_%d = %d," i (2 * i))

(* Module `m2` includes `m1`, which includes `m0`, and `main` includes all. *)
let module_file i =
  let text =
    if i = 0 then {|int next(int n) {
    return n + 1;
}
|}
    else
      Format.asprintf
        {|module before = #include "m%d";

int next(int n) {
    return before::next(n) + 1;
}
|}
        (i - 1)
  in
  (Format.asprintf "m%d.clm" i, text)

let module_files n = List.init n module_file

let includes n =
  repeat n @@ fun i -> Format.asprintf {|module m%d = #include "m%d";|} i i

let functor_ =
  {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module reversed(elem : Ord) {
    type Key = elem::Key;
    int calls = 0;

    int compare(Key a, Key b) {
        calls++;
        return elem::compare(b, a);
    }
}|}

(* Each application has an argument of its own, so that none is made twice. *)
let argument_file i =
  ( Format.asprintf "key%d.clm" i,
    {|type Key = int;

int compare(Key a, Key b) {
    return a - b;
}
|} )

let argument_files n = List.init n argument_file

let applications n =
  repeat n @@ fun i ->
  Format.asprintf
    {|module key%d = #include "key%d";
module down%d = reversed(key%d);|} i i i
    i

let errors n =
  repeat n @@ fun i ->
  Format.asprintf {|int wrong_%d() {
    return missing_%d;
}|} i i

let constructs =
  [
    {
      name = "functions";
      sizes = [ 250; 500; 1000 ];
      program = (fun n -> compiles (main (functions n)));
    };
    {
      name = "locals";
      sizes = [ 500; 1000; 2000 ];
      program = (fun n -> compiles (main (locals n)));
    };
    {
      name = "enum-values";
      sizes = [ 500; 1000; 2000 ];
      program = (fun n -> compiles (main (enum_values n)));
    };
    {
      name = "modules";
      sizes = [ 50; 100; 200 ];
      program = (fun n -> compiles (main ~others:(module_files n) (includes n)));
    };
    {
      name = "functor-applications";
      sizes = [ 25; 50; 100 ];
      program =
        (fun n ->
          functor_ ^ "\n\n" ^ applications n
          |> main ~others:(argument_files n)
          |> compiles);
    };
    {
      name = "errors";
      sizes = [ 250; 500; 1000 ];
      program = (fun n -> { files = main (errors n); expected = Errors n });
    };
  ]

let mixed n =
  [ includes n; functor_; applications n; enum_values n; functions n; locals n ]
  |> String.concat "\n\n"
  |> main ~others:(module_files n @ argument_files n)
  |> compiles
