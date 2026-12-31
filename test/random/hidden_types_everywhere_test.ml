(* A type that `lib.clmi` hides, behind a pointer in every place where one can be:

     // lib.clmi                                  // lib.clm
     type T;                                      type T = double;
     int read(T* p);
     int(T* )* reader();
     T*[2] kept_pair;

   `main.clm` passes a `T*` on by itself, in an array, a slice and a struct, and to
   functions that it calls by name and through pointers from both files. The program
   is the same for each kind of [T], and prints a 7 for each way. The C files have to
   agree on every type. *)

type kind = {
  name : string;
  before : string;  (** what `lib.clm` has above the type *)
  ty : string;
  first : string;  (** what the variable `kept` starts as *)
  seven : string;  (** gives 7 for `T* p` *)
  set : string;  (** a statement to run before `kept` is used *)
  others : (string * string) list;  (** more files *)
}

let kind ?(before = "") ?(set = "") ?(others = []) name ty ~first ~seven =
  { name; before; ty; first; seven; set; others }

let low =
  [
    ("low.clmi", {|type V;
int seven_of(V* v);
V* fresh();
|});
    ( "low.clm",
      {|type V = int(int)*;
int give(int n) {
    return n + 7;
}
V kept = give;
int seven_of(V* v) {
    return (*v)(0);
}
V* fresh() {
    return &kept;
}
|}
    );
  ]

let kinds =
  let seven = "int seven = 7;\n" in
  [
    kind "a number" "double" ~first:"7.0" ~seven:"(int)*p";
    kind "a struct" "struct { int a; T*? next; }" ~first:"{ 7, nullptr }"
      ~seven:"p.a";
    kind "a union" "union { int a; long b; }" ~first:"{ .a = 7 }" ~seven:"p.a";
    kind "an optional" "int*?" ~before:seven ~first:"&seven" ~seven:"*(*p)!";
    kind "a function pointer" "int(int)*"
      ~before:"int give(int n) {\n    return n + 7;\n}\n" ~first:"give"
      ~seven:"(*p)(0)";
    kind "an array" "int*[2]" ~before:seven ~first:"{ &seven, &seven }"
      ~seven:"*(*p)[1]";
    kind "a slice" "int[]" ~before:"int[3] numbers = { 7, 1, 2 };\n"
      ~first:"numbers[..]" ~seven:"(*p)[0]";
    kind "a struct of a header" "h::pair_t"
      ~before:"module h = #include \"h.h\";\n" ~first:"{ 7, 1 }" ~seven:"p.a"
      ~others:[ ("h.h", "typedef struct { int a; int b; } pair_t;\n") ];
    kind "a type that another file hides" "low::V*?"
      ~before:"module low = #include \"low\";\n" ~first:"nullptr"
      ~seven:"low::seven_of((*p)!)" ~set:"kept = low::fresh();" ~others:low;
  ]

let interface =
  {|type T;
type Holder = struct { T* at; int(T*)* reader; T*[2] both; };

T* get();
int read(T* p);
int read_twice(T** pp);
int read_array(T*[2] pair);
int read_slice(T*[] all);
int read_holder(Holder* holder);
int call(int(T*)* reader, T* p);
int call_caller(int(int(T*)*, T*)* caller, int(T*)* reader, T* p);
int(T*)* reader();
T** behind();
T*[2] pair();
Holder holder();
T* shared;
int(T*)*? chosen;
T*[2] kept_pair;
|}

let implementation { before; ty; first; seven; set; _ } =
  Format.asprintf
    {|%stype T = %s;
T kept = %s;
T* shared = &kept;
int(T*)*? chosen = nullptr;
T*[2] kept_pair = { &kept, &kept };
T* get() {
    %s
    return &kept;
}
int read(T* p) {
    return %s;
}
int read_twice(T** pp) {
    return read(*pp);
}
int read_array(T*[2] pair) {
    return read(pair[1]);
}
int read_slice(T*[] all) {
    return read(all[0]);
}
int read_holder(Holder* holder) {
    return holder.reader(holder.both[1]) - read(holder.at) + 7;
}
int call(int(T*)* reader, T* p) {
    return reader(p);
}
int call_caller(int(int(T*)*, T*)* caller, int(T*)* reader, T* p) {
    return caller(reader, p);
}
int(T*)* reader() {
    return read;
}
T** behind() {
    return &shared;
}
T*[2] pair() {
    return { &kept, shared };
}
Holder holder() {
    return { &kept, read, { &kept, &kept } };
}
|}
    before ty first set seven

let main =
  {|module lib = #include "lib";
module stdio = #include "<stdio.h>";

type Mine = struct { lib::T* at; int(lib::T*)* reader; lib::Holder inner; };

lib::T*? mine = nullptr;
int(lib::T*)* my_reader = lib::read;

int own(lib::T* p) {
    return lib::read(p);
}

int own_caller(int(lib::T*)* reader, lib::T* p) {
    return reader(p);
}

int main() {
    auto p = lib::get();
    mine = p;
    lib::T*[2] two = { p, lib::shared };
    lib::T*[] all = two[..];
    lib::T** pp = &p;
    lib::chosen = own;
    Mine m = { p, lib::reader(), lib::holder() };
    auto pair = lib::pair();
    int(int(lib::T*)*, lib::T*)* caller = own_caller;
    stdio::printf(c"%d %d %d %d\n", lib::read(p), lib::read_twice(pp), lib::read_array(two), lib::read_slice(all));
    stdio::printf(c"%d %d %d\n", lib::call(own, p), lib::call(lib::read, mine!), lib::call_caller(caller, own, p));
    stdio::printf(c"%d %d %d\n", lib::call_caller(lib::call, lib::reader(), *lib::behind()), m.reader(m.at), lib::read_holder(&m.inner));
    stdio::printf(c"%d %d %d\n", lib::chosen!(lib::kept_pair[0]), my_reader(pair[1]), own(m.inner.both[0]));
    stdio::printf(c"%d\n", p == lib::shared && lib::reader() == lib::read ? 7 : 0);
    return 0;
}
|}

let expected = [ "7 7 7 7"; "7 7 7"; "7 7 7"; "7 7 7"; "7" ]

let mistake ({ others; _ } as kind) =
  let files =
    ("lib.clmi", interface)
    :: ("lib.clm", implementation kind)
    :: ("main.clm", main) :: others
  in
  List.iter (fun (name, text) -> Checked.write name text) files;
  let modules =
    List.map (fun (name, _) -> name) files
    |> List.filter (fun name ->
        String.ends_with name ~suffix:".clm" && name <> "main.clm")
  in
  match Checked.compile ~root:"main.clm" modules with
  | Error report -> Some report
  | Ok program -> (
      let c name = Fs.read (Path.of_string (name ^ ".c")) in
      match C_agreement.disagreements (List.map c ("main.clm" :: modules)) with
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
              Some ("printed " ^ String.concat ", " (List.rev lines))))

let%expect_test "every kind of type can be hidden" =
  List.iter
    (fun ({ name; _ } as kind) ->
      let said = Checked.in_new_directory (fun () -> mistake kind) in
      Format.printf "%s: %s@." name (Option.value said ~default:"right"))
    kinds;
  [%expect
    {|
    a number: right
    a struct: right
    a union: right
    an optional: right
    a function pointer: right
    an array: right
    a slice: right
    a struct of a header: right
    a type that another file hides: right
    |}]
