open Machinery
module C = Cst

type replacement =
  | Constants_and_functions
  | Scopes
  | Module_selection
  | Attributes
  | Line_macro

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

let replacement_note = function
  | Constants_and_functions ->
      "a constant is declared with `constexpr`, and code is shared by a \
       function or a generic function"
  | Scopes ->
      "a name is in scope in the module or block that declares it, and is \
       never removed"
  | Module_selection ->
      "code for one target goes in a module of its own, chosen with a `switch` \
       on a constant of the `target` module: `module os = switch (target::os) \
       { case target::OS_LINUX: #include \"os_linux\"; ... };`"
  | Attributes ->
      "a declaration is annotated with an attribute, `[[...]]`, and a file \
       needs no `#pragma once`, as a module is included by name"
  | Line_macro ->
      "`#line` with no argument is the current line number, which cannot be set"

let removed_directive st replacement =
  error st ~label:"a preprocessor directive"
    ~notes:[ replacement_note replacement ]
    (Format.asprintf
       "%a is a preprocessor directive, and there is no preprocessor"
       pp_described (nth st 0))

let report st = Option.iter (removed_directive st) (removed st)

(* A directive has no terminator, so what is skipped is the rest of the line
   it starts on. *)
let line st m =
  report st;
  skip_line st ~stop:(fun _ -> false);
  finish st m C.ErrorTree

let in_expression st =
  let m = open_ st in
  report st;
  skip_line st ~stop:(fun k -> k = Token.Semi);
  close st m C.ErrorTree
