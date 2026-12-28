open Machinery
module C = Cst

(* What Clam has in place of a directive, which the message says. *)
type replacement =
  | Constants_and_functions
  | Scopes
  | Module_selection
  | Attributes
  | Line_macro

(* What replaces the directive at the current token, if it is one. `#line` is a
   macro too, so only C's `#line 12` counts. *)
let removed st =
  match (nth st 0, nth st 1) with
  | Token.Macro_name (Name "define"), _ -> Some Constants_and_functions
  | Token.Macro_name (Name "undef"), _ -> Some Scopes
  | ( Token.Macro_name
        (Name
           ( "if" | "ifdef" | "ifndef" | "elif" | "elifdef" | "elifndef"
           | "else" | "endif" )),
      _ ) ->
      Some Module_selection
  | Token.Macro_name (Name "pragma"), _ -> Some Attributes
  | Token.Macro_name (Name "line"), Token.Int_const _ -> Some Line_macro
  | _ -> None

let at_removed st = Option.is_some (removed st)

let replacement_notes : replacement -> Source.Diagnostic.note list = function
  | Constants_and_functions ->
      [
        Help
          "use `constexpr` for a constant, and a function or a generic \
           function to share code";
      ]
  | Scopes ->
      [
        Note
          "a name is in scope in the module or block that declares it, and is \
           never removed";
      ]
  | Module_selection ->
      [
        Help
          "put code for one target in a module of its own, and choose it with \
           a `switch` on a constant of the `target` module: `module os = \
           switch (target::os) { case target::OS_LINUX: #include \"os_linux\"; \
           ... };`";
      ]
  | Attributes ->
      [
        Help "use an attribute, `[[...]]`, to annotate a declaration";
        Note "a file needs no `#pragma once`, as a module is included by name";
      ]
  | Line_macro ->
      [
        Note
          "`#line` with no argument is the current line number, which cannot \
           be set";
      ]

let removed_directive st replacement =
  error st ~label:"there is no preprocessor"
    ~notes:(replacement_notes replacement)
    (Format.asprintf "preprocessor directive %a is not supported" pp_described
       (nth st 0))

let report st = Option.iter (removed_directive st) (removed st)

(* A directive has no terminator, so what is skipped is the rest of the line
   it starts on. *)
let skip_directive st m =
  report st;
  skip_line st ~stop:(fun _ -> false);
  finish st m C.ErrorTree

let skip_directive_in_expression st =
  let m = open_ st in
  report st;
  skip_line st ~stop:(fun k -> k = Token.Semi);
  close st m C.ErrorTree
