(* Structs of each kind that a header can have, each made from a number and passed
   along every way that a Clam program has for a struct:

     // kinds.h
     struct const_array { const int ids[2]; int n; };
     static inline struct const_array const_array_make(int n) { ... }
     static inline int const_array_is(const struct const_array *p, int n) { ... }

   `make(n)` sets all the members from `n`, and `is(p, n)` says whether they all
   still have what it gave them. So wherever a struct ends up, `is` has to be true
   there. The program prints the name of a kind and of a way where it is not. *)

type kind = {
  name : string;
  before : string;  (** what the header declares first *)
  members : string;
  attribute : string;
  initializer_ : string;
  is_assignable : bool;
      (** The type of an argument of a functor has to be that, so one with a
          `const` member can't go there. *)
  is : string;  (** in C, for a struct at [p] that was made from [n] *)
}

let kind ?(before = "") ?(attribute = "") ?(is_assignable = true) name members
    initializer_ is =
  { name; before; members; attribute; initializer_; is_assignable; is }

let kinds =
  [
    kind "plain" "int a; long b;" "n, n + 1" "p->a == n && p->b == n + 1";
    kind "array" "int cells[3]; char last;" "{ n, n + 1, n + 2 }, (char)n"
      "p->cells[0] == n && p->cells[2] == n + 2 && p->last == n";
    kind "array_of_arrays" "short cells[2][3];"
      "{ { (short)n, 1, 2 }, { 3, 4, (short)(n + 1) } }"
      "p->cells[0][0] == n && p->cells[1][0] == 3 && p->cells[1][2] == n + 1";
    kind "array_of_structs" "struct cell cells[2]; int n;"
      ~before:"struct cell { char c; int d; };"
      "{ { 'x', n }, { 'y', n + 1 } }, n"
      "p->cells[0].d == n && p->cells[1].c == 'y' && p->cells[1].d == n + 1";
    kind ~is_assignable:false "const_member" "const int id; int uses;"
      "n, n + 1" "p->id == n && p->uses == n + 1";
    kind ~is_assignable:false "const_array" "const int ids[2]; int n;"
      "{ n, n + 1 }, n + 2"
      "p->ids[0] == n && p->ids[1] == n + 1 && p->n == n + 2";
    kind "volatile_array" "volatile int regs[2]; int n;" "{ n, n + 1 }, n + 2"
      "p->regs[0] == n && p->regs[1] == n + 1 && p->n == n + 2";
    kind "bit_fields"
      "unsigned a : 3; int b : 12; int : 0; unsigned char c : 1;"
      "(unsigned)n & 7u, n, 1" "p->a == ((unsigned)n & 7u) && p->b == n && p->c";
    kind "packed" "char a; int b; short cells[3]; long c;"
      ~attribute:"__attribute__((packed)) "
      "(char)n, n, { 1, 2, (short)n }, n + 1"
      "p->a == n && p->b == n && p->cells[2] == n && p->c == n + 1";
    (* On arm64, GCC aligns the copy of an argument to 16 bytes at most, also in
       a program that is only C. *)
    kind "aligned" "char a; int b __attribute__((aligned(16))); char c;"
      ~attribute:"__attribute__((aligned(32))) " "(char)n, n + 1, 3"
      "p->a == n && p->b == n + 1 && p->c == 3 && (unsigned long)p % 16 == 0";
    kind "anonymous"
      "int a; struct { int x; int y; }; union { int u; float f; }; struct { \
       short w; } sizes[2];"
      "n, { 1, n }, { n + 1 }, { { 4 }, { (short)n } }"
      "p->a == n && p->y == n && p->u == n + 1 && p->sizes[1].w == n";
    kind "macro_member" "union { int handler_; long other; } u_; int plain;"
      ~before:"#define handler u_.handler_\n#define plain renamed"
      "{ n }, n + 1" "p->handler == n && p->plain == n + 1";
    kind "function_pointer" "int (*f)(int); int (*table[2])(int); int n;"
      ~before:"static inline int twice(int n) { return n * 2; }"
      "twice, { 0, twice }, n"
      "p->f(n) == 2 * n && !p->table[0] && p->table[1] == p->f && p->n == n";
    kind "enum_member" "enum mode mode; double d; _Bool flag; int (*row)[3];"
      ~before:"enum mode { OFF, ON = 5 };" "ON, n + 0.5, 1, 0"
      "p->mode == ON && p->d == n + 0.5 && p->flag && !p->row";
  ]

let header_of { name; before; members; attribute; initializer_; is; _ } =
  let ty = Format.asprintf "struct %s" name in
  Format.asprintf
    {|%s
struct %s%s { %s };
static inline %s %s_make(int n) { return (%s){ %s }; }
static inline int %s_is(const %s *p, int n) { return %s; }
static inline int %s_visit(int (*visit)(const %s *, int), %s v, int n) { return visit(&v, n); }
static inline int %s_give(int (*take)(%s, int), %s (*make)(int), int n) { return take(make(n), n); }
|}
    before attribute name members ty name ty initializer_ name ty is name ty ty
    name ty ty

(* Put the name of the kind in the place of each `KIND` in [text]. *)
let of_kind text { name; _ } =
  String.concat name (Str.split_delim (Str.regexp_string "KIND") text)

(* [lib.clmi] hides one type for the struct and shows another. *)
let lib_interface =
  of_kind
    {|type Hidden_KIND;
type Shown_KIND = struct k::KIND;

const Hidden_KIND* hide_KIND(const Shown_KIND* p);
bool is_KIND(const Hidden_KIND* p, int n);
Shown_KIND shown_KIND(int n);
|}

let lib =
  of_kind
    {|type Hidden_KIND = struct k::KIND;

const Hidden_KIND* hide_KIND(const Shown_KIND* p) {
    return p;
}

bool is_KIND(const Hidden_KIND* p, int n) {
    return k::KIND_is(p, n) != 0;
}

Shown_KIND shown_KIND(int n) {
    return k::KIND_make(n);
}
|}

let ways =
  of_kind
    {|type Around_KIND = struct {
    char before;
    struct k::KIND inner;
    struct k::KIND[2] two;
    const struct k::KIND*? at;
};

type Either_KIND = enum union {
    int none;
    struct k::KIND some;
};

struct k::KIND global_KIND = {};

int visit_KIND(const struct k::KIND*? p, int n) {
    return k::KIND_is(p, n);
}

int take_KIND(struct k::KIND v, int n) {
    return k::KIND_is(&v, n);
}

struct k::KIND make_KIND(int n) {
    return k::KIND_make(n);
}

struct k::KIND choose_KIND(bool first, struct k::KIND a, struct k::KIND b) {
    return first ? a : b;
}

int payload_KIND(Either_KIND either, int n) {
    switch (either) {
        case .none(_): return 0;
        case .some(v): return k::KIND_is(&v, n);
    }
}

void all_KIND() {
    struct k::KIND a = k::KIND_make(1);
    struct k::KIND b = k::KIND_make(2);
    auto copy = a;
    show(c"KIND: a copy", k::KIND_is(&copy, 1));
    show(c"KIND: chosen", take_KIND(choose_KIND(false, a, b), 2));
    show(c"KIND: a callback with a pointer", k::KIND_visit(visit_KIND, a, 1));
    show(c"KIND: callbacks with a value", k::KIND_give(take_KIND, make_KIND, 3));

    struct k::KIND[3] many = { a, b, k::KIND_make(3) };
    auto copies = many;
    show(c"KIND: an array", k::KIND_is(&copies[1], 2));
    struct k::KIND[] slice = copies[1..];
    show(c"KIND: a slice", take_KIND(slice[1], 3));

    Around_KIND around = { 'x', a, { b, many[2] }, &many[0] };
    auto other = around;
    show(c"KIND: a member", k::KIND_is(&other.inner, 1));
    show(c"KIND: a member in an array", take_KIND(other.two[1], 3));
    show(c"KIND: behind an optional", k::KIND_is(other.at!, 1));

    show(c"KIND: a payload", payload_KIND({ .some = b }, 2));
    auto shown = lib::shown_KIND(6);
    show(c"KIND: another module", k::KIND_is(&shown, 6));
    show(c"KIND: a hidden type", lib::is_KIND(lib::hide_KIND(&shown), 6) ? 1 : 0);
}
|}

let through_functor =
  of_kind
    {|module wrapped_KIND {
    type S = struct k::KIND;

    S make(int n) {
        return k::KIND_make(n);
    }
}

module pairs_KIND = pairs(wrapped_KIND);

void functor_KIND() {
    auto pair = pairs_KIND::make(4);
    show(c"KIND: a functor", k::KIND_is(&pair.second, 5));
}
|}

let main =
  let assignable = List.filter (fun kind -> kind.is_assignable) kinds in
  {|module k = #include "kinds.h";
module lib = #include "lib";
module stdio = #include "<stdio.h>";

module type Made {
    type S;
    S make(int n);
}

module pairs(m : Made) {
    type Pair = struct { m::S first; m::S second; };

    Pair make(int n) {
        return { m::make(n), m::make(n + 1) };
    }
}

void show(const char* way, int is_right) {
    if (is_right == 0) {
        stdio::printf(c"%s\n", way);
    }
}

|}
  ^ String.concat "\n"
      (List.map ways kinds @ List.map through_functor assignable)
  ^ "\nint main() {\n"
  ^ String.concat "" (List.map (of_kind "    all_KIND();\n") kinds)
  ^ String.concat "" (List.map (of_kind "    functor_KIND();\n") assignable)
  ^ "    stdio::printf(c\"done\\n\");\n    return 0;\n}\n"

let%expect_test "a struct of a header stays as it is on every way" =
  let each text = String.concat "\n" (List.map text kinds) in
  Checked.in_new_directory (fun () ->
      Checked.write "kinds.h" ("#pragma once\n" ^ each header_of);
      Checked.write "lib.clmi"
        ("module k = #include \"kinds.h\";\n\n" ^ each lib_interface);
      Checked.write "lib.clm" (each lib);
      Checked.write "main.clm" main;
      match Checked.compile ~root:"main.clm" [ "lib.clm" ] with
      | Error report -> print_string report
      | Ok program -> (
          let c name = Fs.read (Path.of_string name) in
          C_agreement.disagreements [ c "main.clm.c"; c "lib.clm.c" ]
          |> List.iter print_endline;
          let (), outcome =
            Process.fold_lines (At program) [] ~init:() ~f:(fun () ->
                print_endline)
          in
          match outcome with
          | Exited 0 -> ()
          | Exited _ | Killed_by _ -> print_endline "the program failed"));
  [%expect {| done |}]
