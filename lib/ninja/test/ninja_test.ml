let file = Path.of_string
let copy = Ninja.(rule ~name:"copy" [ words [ "cp" ]; inputs; output ])

let show ?(default = "out") builds =
  match
    Ninja.to_string ~comment:"A test." ~required_version:"1.11"
      ~build_dir:(file "target") ~default:(file default) builds
  with
  | Ok text -> print_string text
  | Error error -> Format.printf "error: %a@." Ninja.pp_error error

let%expect_test "a step with only an output and inputs" =
  show [ Ninja.build copy ~output:(file "out") [ file "a"; file "b" ] ];
  [%expect
    {|
    # A test.
    ninja_required_version = 1.11
    builddir = target

    rule copy
      command = 'cp' ${in} ${out}
      description = copy ${in}

    build out: copy a b

    default out
    |}]

let%expect_test "a step with everything" =
  let mode = Ninja.var "mode" in
  let compile =
    Ninja.(
      rule ~name:"compile" ~restat:true
        ~description:[ words [ "making" ]; output ]
        [ words [ "cc" ]; value mode; inputs; flag "-MF" depfile ])
  in
  show
    [
      Ninja.build compile ~output:(file "out")
        ~also:[ file "log" ]
        ~implicit:[ file "tool" ]
        ~order_only:[ file "header" ]
        ~set:[ (mode, [ Ninja.words [ "-O" ]; Ninja.paths [ file "x y" ] ]) ]
        [ file "a" ];
      Ninja.phony ~output:(file "all") [ file "out" ];
    ];
  [%expect
    {|
    # A test.
    ninja_required_version = 1.11
    builddir = target

    rule compile
      command = 'cc' ${mode} ${in} '-MF' ${out}.d
      description = making ${out}
      depfile = ${out}.d
      deps = gcc
      restat = 1

    build out | log: compile a | tool || header
      mode = '-O' 'x y'

    build all: phony out

    default out
    |}]

let%expect_test "a rule is written once" =
  show
    [
      Ninja.build copy ~output:(file "b") [ file "a" ];
      Ninja.build copy ~output:(file "out") [ file "b" ];
    ];
  [%expect
    {|
    # A test.
    ninja_required_version = 1.11
    builddir = target

    rule copy
      command = 'cp' ${in} ${out}
      description = copy ${in}

    build b: copy a

    build out: copy b

    default out
    |}]

let%expect_test "what ninja or the shell would read as something else" =
  let odd = "a b$c:d'e" in
  let echo =
    Ninja.(rule ~name:"echo" [ words [ "echo"; odd; "$out" ]; output ])
  in
  show ~default:odd [ Ninja.build echo ~output:(file odd) [ file odd ] ];
  [%expect
    {|
    # A test.
    ninja_required_version = 1.11
    builddir = target

    rule echo
      command = 'echo' 'a b$$c:d'\''e' '$$out' ${out}
      description = echo ${in}

    build a$ b$$c$:d'e: echo a$ b$$c$:d'e

    default a$ b$$c$:d'e
    |}]

let%expect_test "what ninja cannot write" =
  let build path =
    show [ Ninja.build copy ~output:(file "out") [ file path ] ]
  in
  build "a|b";
  build "a\nb";
  let echo = Ninja.(rule ~name:"echo" [ words [ "echo"; "a\nb" ] ]) in
  show [ Ninja.build echo ~output:(file "out") [] ];
  [%expect
    {|
    error: ninja cannot take a path with a `|` or a line break in it: `a|b`
    error: ninja cannot take a path with a `|` or a line break in it: `a
    b`
    error: ninja cannot take a command with a line break in it: `a
    b`
    |}]

let%expect_test "two rules with one name" =
  let other = Ninja.(rule ~name:"copy" [ words [ "ln" ]; inputs; output ]) in
  (try
     show
       [
         Ninja.build copy ~output:(file "b") [ file "a" ];
         Ninja.build other ~output:(file "out") [ file "b" ];
       ]
   with Failure message -> print_endline message);
  [%expect {| two rules of a ninja file have one name |}]
