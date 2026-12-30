(* The parameters of a functor that a module type declares, compared with those of
   the functor that a module has:

     sigs.clm    module type Coll { module f(a : Ord, b : Ord) : Zero; }
     impl.clm    module f(a : sigs::Ord, b : sigs::HasKey) { ... }
     main.clm    module c : sigs::Coll = impl;

   The definition can ask for less than is declared, and not for more. Each pair of
   parameters is compared in each place where such a comparison is made. The
   answers are those that OCaml gives for the same modules. *)

type pair = {
  about : string;
  declared : (string * string) list;
      (** each parameter with its module type, in the module type *)
  defined : (string * string) list;
}

let pairs =
  [
    { about = "same"; declared = [ ("a", "Ord") ]; defined = [ ("a", "Ord") ] };
    {
      about = "less";
      declared = [ ("a", "Ord") ];
      defined = [ ("a", "HasKey") ];
    };
    { about = "more"; declared = [ ("a", "Ord") ]; defined = [ ("a", "More") ] };
    {
      about = "other result type";
      declared = [ ("a", "Ord") ];
      defined = [ ("a", "LongCompare") ];
    };
    {
      about = "type in full asked";
      declared = [ ("a", "Ord") ];
      defined = [ ("a", "IntKey") ];
    };
    {
      about = "type in full given";
      declared = [ ("a", "IntKey") ];
      defined = [ ("a", "Ord") ];
    };
    {
      about = "constraint asked";
      declared = [ ("a", "Ord") ];
      defined = [ ("a", "Ord<Key = int>") ];
    };
    {
      about = "constraint given";
      declared = [ ("a", "Ord<Key = int>") ];
      defined = [ ("a", "Ord") ];
    };
    {
      about = "constraint other";
      declared = [ ("a", "Ord<Key = int>") ];
      defined = [ ("a", "Ord<Key = long>") ];
    };
    {
      about = "enum same";
      declared = [ ("a", "Coloured") ];
      defined = [ ("a", "Coloured") ];
    };
    {
      about = "enum other";
      declared = [ ("a", "Coloured") ];
      defined = [ ("a", "OtherColours") ];
    };
    {
      about = "enum less";
      declared = [ ("a", "Coloured") ];
      defined = [ ("a", "AnyColour") ];
    };
    {
      about = "enum more";
      declared = [ ("a", "AnyColour") ];
      defined = [ ("a", "Coloured") ];
    };
    {
      about = "struct other";
      declared = [ ("a", "Pointed") ];
      defined = [ ("a", "LongPointed") ];
    };
    {
      about = "struct less";
      declared = [ ("a", "Pointed") ];
      defined = [ ("a", "AnyPoint") ];
    };
    {
      about = "struct more";
      declared = [ ("a", "AnyPoint") ];
      defined = [ ("a", "Pointed") ];
    };
    {
      about = "nested same";
      declared = [ ("a", "Packed") ];
      defined = [ ("a", "Packed") ];
    };
    {
      about = "nested less";
      declared = [ ("a", "Packed") ];
      defined = [ ("a", "PackedKey") ];
    };
    {
      about = "nested more";
      declared = [ ("a", "Packed") ];
      defined = [ ("a", "PackedMore") ];
    };
    {
      about = "nested alias asked";
      declared = [ ("a", "Packed") ];
      defined = [ ("a", "PackedInt") ];
    };
    {
      about = "nested alias given";
      declared = [ ("a", "PackedInt") ];
      defined = [ ("a", "Packed") ];
    };
    {
      about = "second less";
      declared = [ ("a", "Ord"); ("b", "Ord") ];
      defined = [ ("a", "Ord"); ("b", "HasKey") ];
    };
    {
      about = "second more";
      declared = [ ("a", "Ord"); ("b", "Ord") ];
      defined = [ ("a", "Ord"); ("b", "More") ];
    };
    {
      about = "first more second less";
      declared = [ ("a", "Ord"); ("b", "Ord") ];
      defined = [ ("a", "More"); ("b", "HasKey") ];
    };
    {
      about = "dependent same";
      declared = [ ("a", "Ord"); ("b", "Ord<Key = a::Key>") ];
      defined = [ ("a", "Ord"); ("b", "Ord<Key = a::Key>") ];
    };
    {
      about = "dependent dropped";
      declared = [ ("a", "Ord"); ("b", "Ord<Key = a::Key>") ];
      defined = [ ("a", "HasKey"); ("b", "Ord") ];
    };
    {
      about = "dependent asked";
      declared = [ ("a", "Ord"); ("b", "Ord") ];
      defined = [ ("a", "Ord"); ("b", "Ord<Key = a::Key>") ];
    };
    {
      about = "dependent less first";
      declared = [ ("a", "Ord"); ("b", "Ord<Key = a::Key>") ];
      defined = [ ("a", "HasKey"); ("b", "HasKey<Key = a::Key>") ];
    };
    {
      about = "dependent on dropped";
      declared = [ ("a", "IntKey"); ("b", "Ord<Key = a::Key>") ];
      defined = [ ("a", "HasKey"); ("b", "Ord<Key = int>") ];
    };
    {
      about = "dependent wrongly";
      declared = [ ("a", "Ord"); ("b", "Ord<Key = a::Key>") ];
      defined = [ ("a", "Ord"); ("b", "Ord<Key = int>") ];
    };
    {
      about = "renamed";
      declared = [ ("a", "Ord"); ("b", "Ord<Key = a::Key>") ];
      defined = [ ("x", "Ord"); ("y", "Ord<Key = x::Key>") ];
    };
    {
      about = "swapped names";
      declared = [ ("a", "Ord"); ("b", "HasKey") ];
      defined = [ ("b", "Ord"); ("a", "HasKey") ];
    };
    {
      about = "count less";
      declared = [ ("a", "Ord"); ("b", "Ord") ];
      defined = [ ("a", "Ord") ];
    };
    {
      about = "count more";
      declared = [ ("a", "Ord") ];
      defined = [ ("a", "Ord"); ("b", "Ord") ];
    };
  ]

let module_types =
  {|module int_ord = #include "int_ord";

module type HasKey {
    type Key;
}

module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module type More {
    type Key;
    int compare(Key a, Key b);
    int rank(Key a);
}

module type LongCompare {
    type Key;
    long compare(Key a, Key b);
}

module type IntKey {
    type Key = int;
    int compare(Key a, Key b);
}

module type Coloured {
    type Colour = enum { RED, GREEN };
    Colour pick();
}

module type OtherColours {
    type Colour = enum { RED, BLUE };
    Colour pick();
}

module type AnyColour {
    type Colour;
    Colour pick();
}

module type Pointed {
    type Point = struct { int x; int y; };
    Point* origin();
}

module type LongPointed {
    type Point = struct { long x; long y; };
    Point* origin();
}

module type AnyPoint {
    type Point;
    Point* origin();
}

module type Packed {
    module order : Ord;
}

module type PackedKey {
    module order : HasKey;
}

module type PackedMore {
    module order : More;
}

module type PackedInt {
    module order = int_ord;
}

module type Zero { int zero(); }
|}

let int_ord = "type Key = int;\n\nint compare(Key a, Key b) { return a - b; }\n"

(* How the two are compared. *)
type place =
  | Given_type  (** `module c : Coll = impl;` *)
  | By_alias  (** the same, for another name of `impl` *)
  | Nested  (** for a module in the one that gets the type *)
  | Argument  (** `use(impl)`, for a `module use(c : Coll)` *)
  | Interface  (** `module c : Coll;` in a `.clmi` *)
  | Other_functor
      (** Two functors with a parameter each, whose module types have these
          functors. The parameter that is declared has to match the one of the
          definition. *)

let places =
  [
    ("type", Given_type);
    ("alias", By_alias);
    ("nested", Nested);
    ("argument", Argument);
    ("interface", Interface);
    ("functor", Other_functor);
  ]

let parameters ~inside parameters =
  parameters
  |> List.map (fun (name, module_type) ->
      Format.asprintf "%s : %s%s" name inside module_type)
  |> String.concat ", "

let includes names =
  List.map
    (fun name -> Format.asprintf {|module %s = #include "%s";|} name name)
    names
  |> String.concat "\n"

(* The files of a program, without `int_ord.clm`, and those of them to check. *)
let program { declared; defined; _ } place =
  let sigs =
    Format.asprintf
      {|%s
module type Coll { module f(%s) : Zero; }

module type Deep { module inner : Coll; }
|}
      module_types
      (parameters ~inside:"" declared)
  in
  let impl =
    Format.asprintf
      {|%s
module f(%s) {
    int zero() { return 0; }
}
|}
      (includes [ "sigs" ])
      (parameters ~inside:"sigs::" defined)
  in
  let main names rest = ("main.clm", includes names ^ "\n" ^ rest) in
  let others =
    match place with
    | Given_type ->
        [ main [ "sigs"; "impl" ] "module c : sigs::Coll = impl;\n" ]
    | By_alias ->
        [
          main [ "sigs"; "impl" ]
            "module other = impl;\nmodule c : sigs::Coll = other;\n";
        ]
    | Nested ->
        [
          ("pack.clm", {|module inner = #include "impl";
|});
          main [ "sigs"; "pack" ] "module c : sigs::Deep = pack;\n";
        ]
    | Argument ->
        [
          main [ "sigs"; "impl" ]
            "module use(c : sigs::Coll) {}\nmodule u = use(impl);\n";
        ]
    | Interface ->
        [
          ("main.clmi", includes [ "sigs" ] ^ "\nmodule c : sigs::Coll;\n");
          ("main.clm", {|module c = #include "impl";
|});
        ]
    | Other_functor ->
        [
          ( "other.clm",
            Format.asprintf
              {|%s
module type Mine { module f(%s) : sigs::Zero; }

module g(c : Mine) {
    int one() { return 1; }
}
|}
              (includes [ "sigs" ])
              (parameters ~inside:"sigs::" defined) );
          main [ "sigs"; "other" ]
            {|module type User { module g(c : sigs::Coll) : { int one(); }; }

module c : User = other;
|};
        ]
  in
  ("sigs.clm", sigs) :: ("impl.clm", impl) :: others

let answer pair place =
  Checked.in_new_directory (fun () ->
      List.iter
        (fun (name, text) -> Checked.write name text)
        (("int_ord.clm", int_ord) :: program pair place);
      match Checked.check [ "main.clm" ] with
      | Accepted -> "yes"
      | Rejected _ -> "no"
      | Raised exception_ -> exception_)

let%expect_test "a functor can ask for less than its declaration" =
  let row about answers =
    Format.printf "%-24s%s@." about
      (String.concat "" (List.map (Format.asprintf "%-10s") answers))
  in
  row "" (List.map (fun (name, _) -> name) places);
  List.iter
    (fun pair ->
      row pair.about (List.map (fun (_, place) -> answer pair place) places))
    pairs;
  [%expect
    {|
                            type      alias     nested    argument  interface functor
    same                    yes       yes       yes       yes       yes       yes
    less                    yes       yes       yes       yes       yes       no
    more                    no        no        no        no        no        yes
    other result type       no        no        no        no        no        no
    type in full asked      no        no        no        no        no        yes
    type in full given      yes       yes       yes       yes       yes       no
    constraint asked        no        no        no        no        no        yes
    constraint given        yes       yes       yes       yes       yes       no
    constraint other        no        no        no        no        no        no
    enum same               yes       yes       yes       yes       yes       yes
    enum other              no        no        no        no        no        no
    enum less               yes       yes       yes       yes       yes       no
    enum more               no        no        no        no        no        yes
    struct other            no        no        no        no        no        no
    struct less             yes       yes       yes       yes       yes       no
    struct more             no        no        no        no        no        yes
    nested same             yes       yes       yes       yes       yes       yes
    nested less             yes       yes       yes       yes       yes       no
    nested more             no        no        no        no        no        yes
    nested alias asked      no        no        no        no        no        yes
    nested alias given      yes       yes       yes       yes       yes       no
    second less             yes       yes       yes       yes       yes       no
    second more             no        no        no        no        no        yes
    first more second less  no        no        no        no        no        no
    dependent same          yes       yes       yes       yes       yes       yes
    dependent dropped       yes       yes       yes       yes       yes       no
    dependent asked         no        no        no        no        no        yes
    dependent less first    yes       yes       yes       yes       yes       no
    dependent on dropped    yes       yes       yes       yes       yes       no
    dependent wrongly       no        no        no        no        no        no
    renamed                 yes       yes       yes       yes       yes       yes
    swapped names           yes       yes       yes       yes       yes       yes
    count less              no        no        no        no        no        no
    count more              no        no        no        no        no        no
    |}]
