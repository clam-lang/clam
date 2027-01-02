(* Everything that reads C headers has to free what clang keeps for them, or the
   language server grows with each edit. This counts what is parsed and what is
   freed, for programs that end in each way there is. *)

external units_parsed : unit -> int = "units_parsed"
external units_freed : unit -> int = "units_freed"

let options : Driver.options =
  {
    project_root = Path.here;
    include_paths = [];
    defines = [];
    header_directories = C_compiler.(header_directories clang);
    verify = true;
    constexpr_steps = Core_eval.default_steps;
    constexpr_depth = Core_eval.default_depth;
    line_directives = false;
  }

let main = Path.of_string "main.clm"

let count what run =
  let parsed = units_parsed () and freed = units_freed () in
  let result = run () in
  let parsed = units_parsed () - parsed and freed = units_freed () - freed in
  Printf.printf "%s: %s, %d parsed, %d alive\n" what result parsed
    (parsed - freed)

let in_directory files run =
  let directory = Filename.temp_dir "clam-units" "" in
  let write (name, text) =
    Out_channel.with_open_bin (Filename.concat directory name) (fun channel ->
        output_string channel text)
  in
  let remove () =
    Sys.readdir directory
    |> Array.iter (fun name -> Sys.remove (Filename.concat directory name));
    Sys.rmdir directory
  in
  Fun.protect ~finally:remove @@ fun () ->
  List.iter write files;
  Fs.in_directory (Path.of_string directory) run

let compiled () =
  match Driver.compile options Root main with
  | Error failure -> failwith failure
  | Ok { output = Some _; _ } -> "accepted"
  | Ok { output = None; _ } -> "rejected"

let analysed () =
  match Driver.analyse options ~open_files:Driver.Open_files.none main with
  | Error failure -> failwith failure
  | Ok { diagnostics; _ } ->
      (* Counted once, to be printed. *)
      Printf.sprintf "%d diagnostics"
        ((List.length [@alert "-slow_search"]) diagnostics)

let program what files =
  in_directory files @@ fun () ->
  count (what ^ ", compiled") compiled;
  count (what ^ ", analysed") analysed

let uses_a_header =
  ( "main.clm",
    {|module point = #include "point.h";

int main() {
    struct point::point p = { point::LIMIT, 4 };
    return point::length(p) - 7;
}
|}
  )

let has_a_mistake =
  ( "main.clm",
    {|module point = #include "point.h";

int main() {
    return point::LIMIT + missing;
}
|}
  )

let point_header =
  ( "point.h",
    {|#define LIMIT (1 + 2)
struct point { int x; int y; };
static inline int length(struct point p) { return p.x + p.y; }
|}
  )

let two_headers first second =
  [
    ( "main.clm",
      {|module first = #include "first.h";
module second = #include "second.h";

int main() {
    return first::first() + second::second();
}
|}
    );
    ("first.h", first);
    ("second.h", second);
  ]

let frame fields =
  let body =
    Yojson.Safe.to_string (`Assoc (("jsonrpc", `String "2.0") :: fields))
  in
  Printf.sprintf "Content-Length: %d\r\n\r\n%s" (String.length body) body

let notification method_ params =
  frame [ ("method", `String method_); ("params", `Assoc params) ]

(* An editor that opens `main.clm` and changes it [edits] times. *)
let served ~edits () =
  let _, text = uses_a_header in
  let document fields =
    let uri = "file://" ^ Filename.concat (Sys.getcwd ()) "main.clm" in
    ("textDocument", `Assoc (("uri", `String uri) :: fields))
  in
  let initialize =
    frame
      [
        ("id", `Int 0);
        ("method", `String "initialize");
        ("params", `Assoc [ ("capabilities", `Assoc []) ]);
      ]
  in
  let opened =
    notification "textDocument/didOpen"
      [
        document
          [
            ("languageId", `String "clam");
            ("version", `Int 0);
            ("text", `String text);
          ];
      ]
  in
  let edit i =
    let text = text ^ String.make (i + 1) '\n' in
    notification "textDocument/didChange"
      [
        document [ ("version", `Int (i + 1)) ];
        ("contentChanges", `List [ `Assoc [ ("text", `String text) ] ]);
      ]
  in
  Out_channel.with_open_bin "input" (fun channel ->
      initialize :: opened :: List.init edits edit
      |> List.iter (output_string channel));
  In_channel.with_open_bin "input" (fun input ->
      Out_channel.with_open_bin "output" (fun output ->
          Clam_lsp.Server.run
            ~input:(Unix.descr_of_in_channel input)
            ~output:(Unix.descr_of_out_channel output)));
  Printf.sprintf "%d edits" edits

let raised () =
  match
    Clang.with_unit ~macros:Left_out ~args:[ "-xc" ]
      ~path:(Path.of_string "test.c") "int x;" (fun _ -> raise Exit)
  with
  | exception Exit -> "raised"
  | Some _ | None -> "no exception"

let () =
  program "a header" [ uses_a_header; point_header ];
  program "a mistake in the program" [ has_a_mistake; point_header ];
  program "a header with an error"
    [ uses_a_header; ("point.h", "#error \"not for you\"\n") ];
  program "a header that is not there" [ uses_a_header ];
  program "two headers" (two_headers "int first(void);\n" "int second(void);\n");
  program "two declarations that differ"
    (two_headers "int first(void);\nextern int shared;\n"
       "int second(void);\nextern long shared;\n");
  program "a header that rejects the other"
    (two_headers {|#define UNIT 2
int first(void);
|}
       {|#ifdef UNIT
#error "UNIT is already defined"
#endif
int second(void);
|});
  program "a header that the other changes"
    (two_headers {|#define SIZE 7
int first(void);
|}
       {|#ifndef SIZE
#define SIZE 4
#endif
static inline int second(void) { return SIZE; }
|});
  in_directory [ uses_a_header; point_header ] (fun () ->
      count "the language server" (served ~edits:5));
  count "an exception while a unit is read" raised
