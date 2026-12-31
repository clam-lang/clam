type path = string list
type parameter = { name : string; module_type : path }

type specification =
  | Some_type of string
  | Some_go
  | Some_module of { name : string; module_type : path }
  | Same_module of { name : string; is : path }
  | Some_functor of {
      name : string;
      parameters : parameter list;
      makes : specification list;
    }

type module_ =
  | At of path
  | Applied of { functor_ : path; arguments : path list }

type type_ =
  | Same_type of path
  | Pointer_to of path
  | Struct_with_pointer_to of path

type declaration =
  | Module_type of { name : string; declares : specification list }
  | Module of { name : string; is : module_ }
  | Module_with_type of { name : string; module_type : path; is : module_ }
  | Module_with_key of { name : string; is : path }
  | Functor of {
      name : string;
      parameters : parameter list;
      body : declaration list;
    }
  | Written of {
      name : string;
      module_type : path option;
      body : declaration list;
    }
  | Type of { name : string; is : type_ }
  | Go of path list
  | Converts of { name : string; from : path; into : path }
  | Function of { name : string; gives : int; adds : path list }
  | Using of path

type file = {
  name : string;
  interface : specification list option;
  body : declaration list;
}

type expected =
  | As_ocaml_says
  | Accepted
  | Error of string
  | Accepted_unlike_ocaml

type program = {
  files : file list;
  main : declaration list;
  calls : path list;
  expected : expected;
}

type named = { name : string; program : program }

(* Gives what a program has at the top names that no other program has, so that
   all of them can be in one file: `p3_a0::m0` for `a0::m0` in the third. *)
module Unique = struct
  type t = { rename : string -> string; tops : String.Set.t }

  let without names t =
    {
      t with
      tops =
        List.fold ~init:t.tops
          (fun tops name -> String.Set.remove name tops)
          names;
    }

  let name { rename; tops } name =
    if String.Set.mem name tops then rename name else name

  let path t = function first :: rest -> name t first :: rest | [] -> []

  let parameters t =
    List.map (fun { name; module_type } ->
        { name; module_type = path t module_type })

  let names_of_parameters = List.map (fun ({ name; _ } : parameter) -> name)

  let rec specification t = function
    | (Some_type _ | Some_go) as unchanged -> unchanged
    | Some_module { name; module_type } ->
        Some_module { name; module_type = path t module_type }
    | Same_module { name; is } -> Same_module { name; is = path t is }
    | Some_functor { name; parameters = takes; makes } ->
        let inside = without (names_of_parameters takes) t in
        Some_functor
          {
            name;
            parameters = parameters t takes;
            makes = List.map (specification inside) makes;
          }

  let module_ t = function
    | At at -> At (path t at)
    | Applied { functor_; arguments } ->
        Applied
          {
            functor_ = path t functor_;
            arguments = List.map (path t) arguments;
          }

  let type_ t = function
    | Same_type at -> Same_type (path t at)
    | Pointer_to at -> Pointer_to (path t at)
    | Struct_with_pointer_to at -> Struct_with_pointer_to (path t at)

  let declared = function
    | Module_type { name; _ }
    | Module { name; _ }
    | Module_with_type { name; _ }
    | Module_with_key { name; _ }
    | Functor { name; _ }
    | Written { name; _ }
    | Type { name; _ }
    | Converts { name; _ }
    | Function { name; _ } ->
        Some name
    | Go _ | Using _ -> None

  (* [named] gives what the declaration itself is called. *)
  let rec declaration t ~named = function
    | Module_type { name = of_; declares } ->
        Module_type
          { name = named of_; declares = List.map (specification t) declares }
    | Module { name = of_; is } ->
        Module { name = named of_; is = module_ t is }
    | Module_with_type { name = of_; module_type; is } ->
        Module_with_type
          {
            name = named of_;
            module_type = path t module_type;
            is = module_ t is;
          }
    | Module_with_key { name = of_; is } ->
        Module_with_key { name = named of_; is = path t is }
    | Functor { name = of_; parameters = takes; body } ->
        Functor
          {
            name = named of_;
            parameters = parameters t takes;
            body = inside (without (names_of_parameters takes) t) body;
          }
    | Written { name = of_; module_type; body } ->
        Written
          {
            name = named of_;
            module_type = Option.map (path t) module_type;
            body = inside t body;
          }
    | Type { name = of_; is } -> Type { name = named of_; is = type_ t is }
    | Go calls -> Go (List.map (path t) calls)
    | Converts { name = of_; from; into } ->
        Converts { name = named of_; from = path t from; into = path t into }
    | Function { name = of_; gives; adds } ->
        Function { name = named of_; gives; adds = List.map (path t) adds }
    | Using at -> Using (path t at)

  (* What [body] declares hides a name of the program from there on. *)
  and inside t body =
    let add t declaration_ =
      ( without (Option.to_list (declared declaration_)) t,
        declaration t ~named:Fun.id declaration_ )
    in
    List.fold_left_map add t body |> snd

  let program unique { files; main; calls; expected } =
    let rename name = unique ^ "_" ^ name in
    let of_files = List.map (fun ({ name; _ } : file) -> name) files in
    (* What a file declares has the names that it gives, as nothing else is in it. *)
    let in_file = { rename; tops = String.Set.of_list of_files } in
    let in_main =
      {
        rename;
        tops = String.Set.of_list (of_files @ List.filter_map declared main);
      }
    in
    let file { name = of_; interface; body } =
      let seen_by_interface = without (List.filter_map declared body) in_file in
      {
        name = name in_file of_;
        interface =
          Option.map (List.map (specification seen_by_interface)) interface;
        body = inside in_file body;
      }
    in
    {
      name = unique;
      program =
        {
          files = List.map file files;
          main = List.map (declaration in_main ~named:(name in_main)) main;
          calls = List.map (path in_main) calls;
          expected;
        };
    }
end

let format = Format.asprintf
let block first lines last = (first :: List.map (( ^ ) "    ") lines) @ [ last ]
let lines = String.concat "\n"

module Clam = struct
  let path = String.concat "::"

  let parameters parameters =
    parameters
    |> List.map (fun { name; module_type } ->
        format "%s : %s" name (path module_type))
    |> String.concat ", "

  let rec specification = function
    | Some_type name -> [ format "type %s;" name ]
    | Some_go -> [ "int go();" ]
    | Some_module { name; module_type } ->
        [ format "module %s : %s;" name (path module_type) ]
    | Same_module { name; is } -> [ format "module %s = %s;" name (path is) ]
    | Some_functor { name; parameters = takes; makes } ->
        block
          (format "module %s(%s) : {" name (parameters takes))
          (List.concat_map specification makes)
          "};"

  let module_ = function
    | At at -> path at
    | Applied { functor_; arguments } ->
        format "%s(%s)" (path functor_)
          (String.concat ", " (List.map path arguments))

  let type_ = function
    | Same_type at -> path at
    | Pointer_to at -> format "%s*" (path at)
    | Struct_with_pointer_to at -> format "struct { %s* to; }" (path at)

  let go calls =
    [ "int calls = 0;"; "" ]
    @ block "int go() {"
        ([ "calls += 1;"; "int total = calls;" ]
        @ List.map
            (fun at ->
              format "total = (total * 3 + %s::go()) %% 1000;" (path at))
            calls
        @ [ "return total;" ])
        "}"

  let rec declaration = function
    | Module_type { name; declares } ->
        block
          (format "module type %s {" name)
          (List.concat_map specification declares)
          "}"
    | Module { name; is } -> [ format "module %s = %s;" name (module_ is) ]
    | Module_with_type { name; module_type; is } ->
        [ format "module %s : %s = %s;" name (path module_type) (module_ is) ]
    | Module_with_key { name; is } ->
        [
          format "module %s : common::Any<Key = %s::Key> = %s;" name (path is)
            (path is);
        ]
    | Functor { name; parameters = takes; body } ->
        block
          (format "module %s(%s) {" name (parameters takes))
          (List.concat_map declaration body)
          "}"
    | Written { name; module_type; body } ->
        let ascription =
          Option.fold ~none:"" ~some:(fun at -> " : " ^ path at) module_type
        in
        block
          (format "module %s%s {" name ascription)
          (List.concat_map declaration body)
          "}"
    | Type { name; is } -> [ format "type %s = %s;" name (type_ is) ]
    | Go calls -> go calls
    | Converts { name; from; into } ->
        [
          format "%s* %s(%s* value) { return value; }" (path into) name
            (path from);
        ]
    | Function { name; gives; adds } ->
        let added = List.map (fun at -> format " + %s()" (path at)) adds in
        [
          format "int %s() { return %d%s; }" name gives (String.concat "" added);
        ]
    | Using at -> [ format "using module %s;" (path at) ]

  let shared =
    [
      ( "common",
        declaration
          (Module_type { name = "Any"; declares = [ Some_type "Key"; Some_go ] })
      );
      ("x", [ "type Key = int;"; "int go() { return 1; }" ]);
      ("y", [ "type Key = long;"; "int go() { return 2; }" ]);
      ("z", [ "type Key = int;"; "int go() { return 3; }" ]);
    ]

  let includes names =
    List.map (fun name -> format {|module %s = #include "%s";|} name name) names

  let shared_names = List.map (fun (name, _) -> name) shared
  let text all = lines all ^ "\n"

  (* The files of a program, the one with its `main` last. That one has the calls
     too, so that an error in them is an error of this program. A `.clm` sees what
     its `.clmi` includes. *)
  let files { name; program = { files; main; calls; expected = _ } } =
    let texts above { name; interface; body } =
      let body = List.concat_map declaration body in
      match interface with
      | None -> [ (name ^ ".clm", text (includes above @ body)) ]
      | Some declares ->
          let declares = List.concat_map specification declares in
          [
            (name ^ ".clmi", text (includes above @ declares));
            (name ^ ".clm", text body);
          ]
    in
    let add (above, files) ({ name; _ } as file : file) =
      (above @ [ name ], files @ texts above file)
    in
    let above, files = List.fold ~init:(shared_names, []) add files in
    let call at = format "%s::go();" (path at) in
    files
    @ [
        ( name ^ ".clm",
          text
            (includes above
            @ List.concat_map declaration main
            @ block "void call() {" (List.map call calls) "}") );
      ]

  (* One file for all the programs. The C of one is compiled much faster than that
     of a file for each. *)
  let all programs =
    let names { program = { files; _ }; _ } =
      List.map (fun ({ name; _ } : file) -> name) files
    in
    let print { name; program = { calls; _ } } =
      [ format {|c::printf(c"@%s");|} name ]
      @ List.map
          (fun at -> format {|c::printf(c" %%d", %s::go());|} (path at))
          calls
      @ [ {|c::printf(c"\n");|} ]
    in
    text
      ({|module c = #include "<stdio.h>";|}
       :: includes (shared_names @ List.concat_map names programs)
      @ List.concat_map
          (fun { program = { main; _ }; _ } -> List.concat_map declaration main)
          programs
      @ block "int main() {"
          (List.concat_map print programs @ [ "return 0;" ])
          "}")
end

module Ocaml = struct
  let path at = String.concat "." (List.map String.capitalize_ascii at)

  (* `a::T` is `A.t`. *)
  let rec type_path = function
    | [] -> failwith "a type with no name"
    | [ name ] -> String.uncapitalize_ascii name
    | module_ :: rest -> String.capitalize_ascii module_ ^ "." ^ type_path rest

  let parameters parameters =
    parameters
    |> List.map (fun { name; module_type } ->
        format "(%s : %s)" (path [ name ]) (path module_type))
    |> String.concat " "

  let rec specification = function
    | Some_type name -> [ format "type %s" (type_path [ name ]) ]
    | Some_go -> [ "val go : unit -> int" ]
    | Some_module { name; module_type } ->
        [ format "module %s : %s" (path [ name ]) (path module_type) ]
    | Same_module { name; is } ->
        [ format "module %s = %s" (path [ name ]) (path is) ]
    | Some_functor { name; parameters = takes; makes } ->
        block
          (format "module %s %s : sig" (path [ name ]) (parameters takes))
          (List.concat_map specification makes)
          "end"

  let module_ = function
    | At at -> path at
    | Applied { functor_; arguments } ->
        List.map (fun at -> format " (%s)" (path at)) arguments
        |> String.concat ""
        |> ( ^ ) (path functor_)

  let type_ = function
    | Same_type at -> type_path at
    | Pointer_to at -> format "%s ptr" (type_path at)
    | Struct_with_pointer_to at -> format "{ to_ : %s ptr }" (type_path at)

  let go calls =
    [ "let calls = ref 0" ]
    @ block "let go () ="
        ([ "incr calls;"; "let total = !calls in" ]
        @ List.map
            (fun at ->
              format "let total = ((total * 3) + %s.go ()) mod 1000 in"
                (path at))
            calls)
        "    total"

  let rec declaration = function
    | Module_type { name; declares } ->
        block
          (format "module type %s = sig" (path [ name ]))
          (List.concat_map specification declares)
          "end"
    | Module { name; is } ->
        [ format "module %s = %s" (path [ name ]) (module_ is) ]
    | Module_with_type { name; module_type; is } ->
        [
          format "module %s : %s = %s" (path [ name ]) (path module_type)
            (module_ is);
        ]
    | Module_with_key { name; is } ->
        [
          format "module %s : Common.Any with type key = %s.key = %s"
            (path [ name ]) (path is) (path is);
        ]
    | Functor { name; parameters = takes; body } ->
        block
          (format "module %s %s = struct" (path [ name ]) (parameters takes))
          (List.concat_map declaration body)
          "end"
    | Written { name; module_type; body } ->
        let ascription =
          Option.fold ~none:"" ~some:(fun at -> " : " ^ path at) module_type
        in
        block
          (format "module %s%s = struct" (path [ name ]) ascription)
          (List.concat_map declaration body)
          "end"
    | Type { name; is } ->
        [ format "type %s = %s" (type_path [ name ]) (type_ is) ]
    | Go calls -> go calls
    | Converts { name; from; into } ->
        [
          format "let %s (value : %s ptr) : %s ptr = value" name
            (type_path from) (type_path into);
        ]
    | Function { name; gives; adds } ->
        let added =
          List.map (fun at -> format " + %s ()" (type_path at)) adds
        in
        [ format "let %s () = %d%s" name gives (String.concat "" added) ]
    | Using at -> [ format "open %s" (path at) ]

  let shared =
    {|type 'a ptr
module Common = struct
  module type Any = sig type key val go : unit -> int end
end
module X = struct type key = int let go () = 1 end
module Y = struct type key = int64 let go () = 2 end
module Z = struct type key = int let go () = 3 end
|}

  let program { name; program = { files; main; calls; expected = _ } } =
    let file { name; interface; body } =
      let declares =
        match interface with
        | None -> []
        | Some declares ->
            block " : sig" (List.concat_map specification declares) "end"
      in
      block
        (format "module %s%s = struct" (path [ name ]) (lines declares))
        (List.concat_map declaration body)
        "end"
    in
    let print =
      [ format {|let () = print_string "@%s"|} name ]
      @ List.map
          (fun at ->
            format {|let () = Printf.printf " %%d" (%s.go ())|} (path at))
          calls
      @ [ "let () = print_newline ()" ]
    in
    lines
      (block
         (format "module %s = struct" (path [ name ]))
         (List.concat_map file files @ List.concat_map declaration main @ print)
         "end")
    ^ "\n"

  (* Runs each file by itself, so that an error in one does not stop the rest. *)
  let run_each files =
    let name file = format "%S" file in
    format
      {|let () =
  List.iter
    (fun file ->
      Printf.printf "#%%s\n%%!" file;
      ignore
        (Toploop.use_silently Format.std_formatter (Toploop.File file) : bool))
    [ %s ]
|}
      (String.concat "; " (List.map name files))
end

(* What the programs print, by their names: `@p12 3 7` is that of `p12`. *)
let printed program arguments =
  let add (outputs, all) line =
    let outputs =
      match String.split_on_char ' ' line with
      | first :: values when String.starts_with ~prefix:"@" first ->
          String.Map.add (String.drop 1 first) values outputs
      | _ -> outputs
    in
    (outputs, line :: all)
  in
  let (outputs, all), _ =
    Process.fold_lines program arguments ~init:(String.Map.empty, []) ~f:add
  in
  (outputs, List.rev all)

(* What `ocaml` says of a program, after the line with the name of its file. *)
let said_by_ocaml { name; _ } all =
  let rec until_next = function
    | line :: rest when not (String.starts_with ~prefix:"#" line) ->
        line :: until_next rest
    | _ -> []
  in
  let rec find = function
    | line :: rest when line = format "#%s.ml" name -> until_next rest
    | _ :: rest -> find rest
    | [] -> []
  in
  lines (find all)

let print_program program ~clam ~ocaml =
  Format.printf "@.Program %s@." program.name;
  Clam.files program
  |> List.iter (fun (name, text) -> Format.printf "--- %s@.%s" name text);
  Format.printf "--- clamc@.%s@.--- %s.ml@.%s--- ocaml@.%s@." clam program.name
    (Ocaml.program program) ocaml

let run_ocaml programs =
  let file { name; _ } = name ^ ".ml" in
  Checked.write "shared.ml" Ocaml.shared;
  List.iter
    (fun program -> Checked.write (file program) (Ocaml.program program))
    programs;
  Checked.write "all.ml"
    (Ocaml.run_each ("shared.ml" :: List.map file programs));
  printed (On_path "ocaml") [ "-I"; "+compiler-libs"; "all.ml" ]

(* Whether a file has code of its own. That of a functor is where it is applied,
   and the C of a file that has nothing else is not worth the time. *)
let has_code =
  List.exists (function
    | Go _ | Converts _ | Function _ | Written _ | Module _ | Module_with_type _
    | Module_with_key _ ->
        true
    | Module_type _ | Functor _ | Type _ | Using _ -> false)

let run_clam programs =
  Checked.write "all.clm" (Clam.all programs);
  let files_with_code { program = { files; _ }; _ } =
    List.filter_map
      (fun ({ name; body; interface = _ } : file) ->
        if has_code body then Some (name ^ ".clm") else None)
      files
  in
  match
    [ "x.clm"; "y.clm"; "z.clm" ] @ List.concat_map files_with_code programs
    |> Checked.compile ~root:"all.clm"
  with
  | Ok executable -> printed (At executable) []
  | Error said -> (String.Map.empty, [ said ])

let without_conversions { name; program } =
  let main =
    List.filter
      (function
        | Converts _ -> false
        | Module_type _ | Module _ | Module_with_type _ | Module_with_key _
        | Functor _ | Written _ | Type _ | Go _ | Function _ | Using _ ->
            true)
      program.main
  in
  { name = name ^ "_without"; program = { program with main } }

let write_shared () =
  Clam.shared
  |> List.iter (fun (name, all) ->
      Checked.write (name ^ ".clm") (Clam.text all))

(* What Clam says of [program], whose files it writes. *)
let check_named program =
  let files = Clam.files program in
  List.iter (fun (name, text) -> Checked.write name text) files;
  List.map (fun (name, _) -> name) files
  |> List.filter (String.ends_with ~suffix:".clm")
  |> Checked.check

let check_by_clam program =
  Checked.in_new_directory (fun () ->
      write_shared ();
      match check_named { name = "main"; program } with
      | Accepted -> []
      | Rejected { messages; report = _ } -> messages
      | Raised message -> failwith message)

let compare_with_ocaml ~count make =
  let programs =
    List.init count (fun seed ->
        make (Random.State.make [| seed |])
        |> Unique.program (format "p%d" seed))
  in
  Checked.in_new_directory (fun () ->
      write_shared ();
      let checked =
        List.map (fun program -> (program, check_named program)) programs
      in
      let accepted =
        List.filter_map
          (function
            | program, Checked.Accepted -> Some program
            | _, (Rejected _ | Raised _) -> None)
          checked
      in
      let by_ocaml, ocaml_said =
        List.filter
          (fun { program = { expected; _ }; _ } ->
            expected = Accepted_unlike_ocaml)
          programs
        |> List.map without_conversions
        |> List.append programs |> run_ocaml
      in
      let by_clam, clam_said = run_clam accepted in
      let judge (accepted, rejected) (({ name; _ } as program), verdict) =
        let differs clam =
          print_program program ~clam ~ocaml:(said_by_ocaml program ocaml_said);
          (accepted, rejected)
        in
        let is_mistake =
          match program.program.expected with
          | Error _ -> true
          | As_ocaml_says | Accepted | Accepted_unlike_ocaml -> false
        in
        let is_as_expected messages =
          match program.program.expected with
          | As_ocaml_says -> true
          | Accepted | Accepted_unlike_ocaml -> false
          | Error start -> (
              match messages with
              | [ message ] -> String.starts_with ~prefix:start message
              | [] | _ :: _ :: _ -> false)
        in
        let by_ocaml =
          let said name = String.Map.find_opt name by_ocaml in
          match (program.program.expected, said name) with
          | (As_ocaml_says | Accepted | Error _), said -> said
          | Accepted_unlike_ocaml, None -> said (name ^ "_without")
          (* It is as OCaml says after all, so the test is wrong. *)
          | Accepted_unlike_ocaml, Some _ -> None
        in
        match ((verdict : Checked.verdict), by_ocaml) with
        | Accepted, Some _ when is_mistake -> differs "accepts it"
        | Accepted, Some expected -> (
            match String.Map.find_opt name by_clam with
            | Some values when List.equal String.equal values expected ->
                (accepted + 1, rejected)
            | Some values -> differs (String.concat " " values)
            | None -> differs (lines clam_said))
        | Rejected { messages; report = _ }, None when is_as_expected messages
          ->
            (accepted, rejected + 1)
        | Accepted, None -> differs "accepts it"
        | Rejected { report; messages = _ }, (Some _ | None) -> differs report
        | Raised exception_, _ -> differs exception_
      in
      let accepted, rejected = List.fold ~init:(0, 0) judge checked in
      Format.printf "%d accepted, %d rejected@." accepted rejected)
