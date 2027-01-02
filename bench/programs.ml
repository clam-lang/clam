type expected = Compiles | Errors of int
type t = { files : (string * string) list; expected : expected }
type construct = { name : string; sizes : int list; program : int -> t }

type edited = {
  name : string;
  sizes : int list;
  program : int -> t;
  edited_main : int -> string;
}

let repeat n f = String.concat "\n" (List.init n f)
let main ?(others = []) text = ("main.clm", text ^ "\n") :: others
let compiles files = { files; expected = Compiles }

(* Each function calls the one before it. *)
let functions n =
  let function_ i =
    let otherwise =
      if i = 0 then "b" else Format.asprintf "larger_%d(b, a)" (i - 1)
    in
    Format.asprintf
      {|int larger_%d(int a, int b) {
    if (a > b) {
        return a;
    }
    return %s;
}|}
      i otherwise
  in
  repeat n function_

(* Each local is made from the one before it. *)
let locals n =
  Format.asprintf
    {|int count(int x0) {
%s
    return x%d;
}|}
    (repeat n @@ fun i -> Format.asprintf "    int x%d = x%d + 1;" (i + 1) i)
    n

(* The length of each array calls a function that is declared below it, and each
   constant calls it with the one before. *)
let constexpr_calls n =
  let call i =
    Format.asprintf
      {|int[next_%d(1)] cells_%d = {};
constexpr int next_%d(int n) { return n %% 7 + 1; }
constexpr int VALUE_%d = next_%d(VALUE_%d);|}
      i i i (i + 1) i i
  in
  Format.asprintf {|constexpr int VALUE_0 = 1;
%s|} (repeat n call)

(* Each length calls a function that uses a struct which is declared below it, and
   whose own length calls the next function. *)
let constexpr_structs n =
  let call i =
    Format.asprintf
      {|constexpr int size_%d() {
    Row%d row = {};
    return row.value + 1;
}
type Row%d = struct { int value; int[size_%d()] cells; };|}
      i i i (i + 1)
  in
  Format.asprintf
    {|int[size_0()] cells = {};
%s
constexpr int size_%d() { return 1; }|}
    (repeat n call) n

(* Each struct points to the one before it, and each has a function that runs with
   a value of it. *)
let constexpr_struct_pointers n =
  let call i =
    Format.asprintf
      {|type Node%d = struct { int value; Node%d*? before; };
constexpr int size_%d() {
    Node%d node = {};
    return node.value + 1;
}
int[size_%d()] cells_%d = {};|}
      (i + 1) i i (i + 1) i i
  in
  Format.asprintf {|type Node0 = struct { int value; };
%s|} (repeat n call)

(* Each struct holds the one before it, and the one that holds all of them is made
   and assigned in each function. *)
let nested_struct_uses n =
  let struct_ i =
    Format.asprintf "type Nested%d = struct { Nested%d inner; };" (i + 1) i
  in
  let function_ i =
    Format.asprintf
      {|void clear_%d(Nested%d* nested) {
    *nested = {};
}|}
      i n
  in
  Format.asprintf {|type Nested0 = struct { int value; };
%s
%s|}
    (repeat n struct_) (repeat n function_)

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

(* As [module_file], and each module imports a header of its own too. The header
   names the struct of the one before it, which only that one defines. *)
let module_with_header_files i =
  let header =
    let before =
      if i = 0 then ""
      else
        Format.asprintf {|struct s%d;

int peek%d(struct s%d* p);

|} (i - 1) i
          (i - 1)
    in
    Format.asprintf {|%sstruct s%d {
    int x;
};
|} before i
  in
  let before =
    if i = 0 then ""
    else Format.asprintf {|module before = #include "m%d";
|} (i - 1)
  in
  let next = if i = 0 then "v.x + 1" else "before::next(v.x) + 1" in
  [
    (Format.asprintf "h%d.h" i, header);
    ( Format.asprintf "m%d.clm" i,
      Format.asprintf
        {|%smodule h = #include "h%d.h";

int next(int n) {
    struct h::s%d v = { n };
    return %s;
}
|}
        before i i next );
  ]

let includes n =
  repeat n @@ fun i -> Format.asprintf {|module m%d = #include "m%d";|} i i

let nested_modules n =
  repeat n @@ fun i ->
  Format.asprintf
    {|module inner%d : Counter {
    int count = 0;

    int add(int by) {
        count += by;
        return count;
    }
}|}
    i

let functor_with_modules n =
  let module_ i =
    Format.asprintf
      {|    module inner%d {
        type Held = struct { elem::Key key; };

        int add(Held held) {
            total += %d;
            return elem::compare(held.key, held.key) + total;
        }
    }|}
      i i
  in
  Format.asprintf
    {|module holds(elem : Ord) {
    int total = 0;

%s
}|}
    (repeat n module_)

let counter = {|module type Counter {
    int add(int by);
}|}

let functor_ =
  {|module key = #include "key";

module type Ord {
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

let argument_file =
  ( "key.clm",
    {|type Key = int;

int compare(Key a, Key b) {
    return a - b;
}
|} )

(* All applications have the same argument, as a module for each would cost more
   than the applications do. *)
let applications n =
  repeat n @@ fun i -> Format.asprintf "module down%d = reversed(key);" i

(* Each module has a functor and a struct of its own, and none includes another.
   `main` applies each functor once. *)
let functor_file i =
  let text =
    {|type Count = struct {
    int calls;
};

module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module reversed(elem : Ord) {
    Count count = { 0 };

    int compare(elem::Key a, elem::Key b) {
        count.calls++;
        return elem::compare(b, a);
    }
}
|}
  in
  (Format.asprintf "m%d.clm" i, text)

let functor_files n = List.init n functor_file

let applications_of_others n =
  repeat n @@ fun i -> Format.asprintf "module down%d = m%d::reversed(key);" i i

(* Each functor passes its parameter on to the one before it, and applies the
   functor in it too. So `m::make` in the first leads through all of them to
   `makers::make`. *)
let makers_file =
  ( "makers.clm",
    {|module type Any { type Key; }

module type Made {
    type Cell;
    Cell*? none();
}

module type Makes { module make(elem : Any) : Made; }

module make(elem : Any) {
    type Cell = struct { elem::Key* key; };

    Cell*? none() {
        return nullptr;
    }
}|}
  )

let functor_passed_on i =
  let below =
    if i = 0 then ""
    else Format.asprintf "\n    module below = pass%d(m, elem);" (i - 1)
  in
  Format.asprintf
    {|module pass%d(m : makers::Makes, elem : makers::Any) {%s
    module made = m::make(elem);

    made::Cell*? none() {
        return made::none();
    }
}|}
    i below

let functors_passed_on n =
  String.concat "\n\n"
    [
      {|module key = #include "key";
module makers = #include "makers";|};
      repeat n functor_passed_on;
      Format.asprintf "module all = pass%d(makers, key);" (n - 1);
    ]

(* Each `down` has the application around it in it, and so has the `e` beside it,
   which is the `down` of the functor that applies this one. *)
let functor_with_nested_arguments i =
  if i = 0 then
    {|module made0(e : Any, o : Any) {
    type Set = struct {
        e::Key k;
        o::Key l;
    };
}|}
  else
    Format.asprintf
      {|module made%d(e : Any, o : Any) {
    module down = copy(e);
    module below = made%d(down, e);

    type Set = below::Set;
}|}
      i (i - 1)

let long_constant_expression n =
  let sum = String.concat " + " (List.init n (fun _ -> "twice(ONE)")) in
  Format.asprintf
    {|constexpr int ONE = 1;

constexpr int twice(int n) {
    return 2 * n;
}

int[%s] cells = {};|}
    sum

let nested_parentheses n =
  Format.asprintf "constexpr int ONE = 1;\n\nint[%sONE%s] cells = {};"
    (String.make n '(') (String.make n ')')

let nested_arguments n =
  String.concat "\n\n"
    [
      {|module key = #include "key";

module type Any {
    type Key;
}

module copy(e : Any) {
    type Key = e::Key;
}|};
      repeat n functor_with_nested_arguments;
      Format.asprintf "module all = made%d(key, key);" (n - 1);
      {|all::Set* same(all::Set* set) {
    return set;
}|};
    ]

(* The interface of each module only declares its `s`, so its `.clm` is read too, to
   find out which module that is. *)
let declaring_files i =
  [
    ( Format.asprintf "m%d.clmi" i,
      {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module s : Ord;
|}
    );
    (Format.asprintf "m%d.clm" i, {|module s = #include "key";
|});
  ]

(* The interface of each module only declares its functor, and `main` applies each
   once. So the body is read from the `.clm`. *)
let functor_declaring_files i =
  let types =
    {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type CellOf {
    type Key;
    type Cell;
    int bump(Key key);
}

module reversed(elem : Ord) : CellOf<Key = elem::Key>;
|}
  in
  let body =
    {|module reversed(e : Ord) {
    type Key = e::Key;
    type Cell = struct { int count; };
    int count = 0;

    int bump(Key key) {
        count++;
        return count + e::compare(key, key);
    }
}
|}
  in
  [ (Format.asprintf "m%d.clmi" i, types); (Format.asprintf "m%d.clm" i, body) ]

let uses_of_declared n =
  repeat n @@ fun i ->
  Format.asprintf
    {|m%d::s::Key* same_%d(m%d::s::Key* key) {
    return key;
}|}
    i i i

(* Each struct points to the one before it, and a C function takes a pointer to
   each. So every declaration leads to all of the structs before. *)
let structs_passed_to_c n =
  let struct_ i =
    let previous =
      if i = 0 then "" else Format.asprintf "\n    Shown%d*? previous;" (i - 1)
    in
    Format.asprintf {|type Shown%d = struct {
    int n;%s
};|} i previous
  in
  let declared i = Format.asprintf "extern void c_%d(Shown%d* shown);" i i in
  repeat n struct_ ^ "\n\n" ^ repeat n declared

(* A header with one struct. Its members are structs that have no name. *)
let struct_of_nameless n =
  Format.asprintf "struct whole {\n%s\n};\n"
    (repeat n (Format.asprintf "    struct { int a; } m%d;"))

(* A header with one struct, in which [n] are nested. Every other one is an
   anonymous member. *)
let nested_struct n =
  let rec nested level =
    if level = n then "int last;"
    else
      let name =
        if level mod 2 = 0 then "" else Format.asprintf " in%d" level
      in
      Format.asprintf "struct { int a%d; %s }%s;" level
        (nested (level + 1))
        name
  in
  Format.asprintf "struct whole { %s };\n" (nested 0)

let copies_struct =
  {|module h = #include "whole.h";

void copy(struct h::whole* to, struct h::whole* from) {
    *to = *from;
}|}

let conditional_chain n =
  let part i = Format.asprintf "n == %d ? %d :" i (i + 1) in
  Format.asprintf
    {|int chain(int n) {
    return
%s
        0;
}|}
    (repeat n part)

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
      name = "constexpr-calls";
      sizes = [ 250; 500; 1000 ];
      program = (fun n -> compiles (main (constexpr_calls n)));
    };
    {
      name = "constexpr-structs";
      sizes = [ 250; 500; 1000 ];
      program = (fun n -> compiles (main (constexpr_structs n)));
    };
    {
      name = "constexpr-struct-pointers";
      sizes = [ 250; 500; 1000 ];
      program = (fun n -> compiles (main (constexpr_struct_pointers n)));
    };
    {
      name = "long-constant-expression";
      sizes = [ 500; 1000; 2000 ];
      program = (fun n -> compiles (main (long_constant_expression n)));
    };
    {
      name = "nested-parentheses";
      sizes = [ 1000; 2000; 4000 ];
      program = (fun n -> compiles (main (nested_parentheses n)));
    };
    {
      name = "nested-struct-uses";
      sizes = [ 250; 500; 1000 ];
      program = (fun n -> compiles (main (nested_struct_uses n)));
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
      name = "modules-with-headers";
      sizes = [ 25; 50; 100 ];
      program =
        (fun n ->
          compiles
            (main
               ~others:(List.concat (List.init n module_with_header_files))
               (includes n)));
    };
    {
      name = "header-struct-members";
      sizes = [ 500; 1000; 2000 ];
      program =
        (fun n ->
          main ~others:[ ("whole.h", struct_of_nameless n) ] copies_struct
          |> compiles);
    };
    {
      name = "header-struct-nesting";
      sizes = [ 50; 100; 200 ];
      program =
        (fun n ->
          main ~others:[ ("whole.h", nested_struct n) ] copies_struct
          |> compiles);
    };
    {
      name = "conditional-chain";
      sizes = [ 500; 1000; 2000 ];
      program = (fun n -> compiles (main (conditional_chain n)));
    };
    {
      name = "nested-modules";
      sizes = [ 100; 200; 400 ];
      program = (fun n -> compiles (main (counter ^ "\n\n" ^ nested_modules n)));
    };
    {
      name = "functor-applications";
      sizes = [ 100; 200; 400 ];
      program =
        (fun n ->
          functor_ ^ "\n\n" ^ applications n
          |> main ~others:[ argument_file ]
          |> compiles);
    };
    {
      name = "modules-with-functors";
      sizes = [ 50; 100; 200 ];
      program =
        (fun n ->
          [
            {|module key = #include "key";|};
            includes n;
            applications_of_others n;
          ]
          |> String.concat "\n\n"
          |> main ~others:(argument_file :: functor_files n)
          |> compiles);
    };
    {
      name = "functors-passed-on";
      sizes = [ 25; 50; 100 ];
      program =
        (fun n ->
          functors_passed_on n
          |> main ~others:[ argument_file; makers_file ]
          |> compiles);
    };
    {
      name = "nested-arguments";
      sizes = [ 10; 20; 40 ];
      program =
        (fun n ->
          nested_arguments n |> main ~others:[ argument_file ] |> compiles);
    };
    {
      name = "modules-declared";
      sizes = [ 50; 100; 200 ];
      program =
        (fun n ->
          [ includes n; uses_of_declared n ]
          |> String.concat "\n\n"
          |> main
               ~others:
                 (argument_file :: List.concat (List.init n declaring_files))
          |> compiles);
    };
    {
      name = "functors-declared";
      sizes = [ 50; 100; 200 ];
      program =
        (fun n ->
          [
            {|module key = #include "key";|};
            includes n;
            applications_of_others n;
          ]
          |> String.concat "\n\n"
          |> main
               ~others:
                 (argument_file
                 :: List.concat (List.init n functor_declaring_files))
          |> compiles);
    };
    {
      name = "structs-passed-to-c";
      sizes = [ 250; 500; 1000 ];
      program = (fun n -> compiles (main (structs_passed_to_c n)));
    };
    {
      name = "modules-in-functor";
      sizes = [ 100; 200; 400 ];
      program =
        (fun n ->
          [ functor_; functor_with_modules n; "module holder = holds(key);" ]
          |> String.concat "\n\n"
          |> main ~others:[ argument_file ]
          |> compiles);
    };
    {
      name = "errors";
      sizes = [ 250; 500; 1000 ];
      program = (fun n -> { files = main (errors n); expected = Errors n });
    };
  ]

(* An interface of 50 structs and 50 functions that take them. *)
let interface_file i =
  let declarations j =
    Format.asprintf {|type T%d = struct { int x; int y; };
int f%d(T%d* p);|} j
      j j
  in
  (Format.asprintf "m%d.clmi" i, repeat 50 declarations ^ "\n")

let interface_files n = List.init n interface_file

(* An interface that takes a type of a C header, as most of a program that
   prints does. *)
let interface_with_stdio i =
  ( Format.asprintf "m%d.clmi" i,
    {|module c = #include "<stdio.h>";

void print(c::FILE* file);
|} )

(* The edit between two checks changes what [answer] returns. *)
let with_answer value text =
  Format.asprintf {|%s

int answer() {
    return %d;
}|} text value

let before_edit ?others text = main ?others (with_answer 1 text)
let after_edit text = with_answer 2 text ^ "\n"

let edited =
  [
    {
      name = "interfaces-with-stdio";
      sizes = [ 100; 200; 400 ];
      program =
        (fun n ->
          compiles
            (before_edit
               ~others:(List.init n interface_with_stdio)
               (includes n)));
      edited_main = (fun n -> after_edit (includes n));
    };
    {
      name = "interfaces";
      sizes = [ 100; 200; 400 ];
      program =
        (fun n ->
          compiles (before_edit ~others:(interface_files n) (includes n)));
      edited_main = (fun n -> after_edit (includes n));
    };
    {
      name = "functions";
      sizes = [ 2000; 4000; 8000 ];
      program = (fun n -> compiles (before_edit (functions n)));
      edited_main = (fun n -> after_edit (functions n));
    };
  ]

let mixed n =
  let modules = 10 in
  [
    includes modules;
    counter;
    nested_modules n;
    functor_;
    applications n;
    enum_values n;
    functions n;
    locals n;
  ]
  |> String.concat "\n\n"
  |> main ~others:(argument_file :: module_files modules)
  |> compiles
