type var = string
type word = Text of string | Inputs | Output | Depfile | Value of var
type args = word list

let words ?(prefix = "") texts =
  List.map (fun text -> Text (Format.asprintf "%s%s" prefix text)) texts

let paths ?prefix paths = List.map Path.to_string paths |> words ?prefix
let flag name args = Text name :: args
let inputs = [ Inputs ]
let output = [ Output ]
let depfile = [ Depfile ]
let var name = name
let value var = [ Value var ]

type rule = {
  name : string;
  command : word list;
  description : word list;
  restat : bool;
}

let rule ?(restat = false) ?description ~name command =
  let description =
    Option.value description ~default:[ words [ name ]; inputs ]
  in
  {
    name;
    command = List.concat command;
    description = List.concat description;
    restat;
  }

type action = Phony | Run of { rule : rule; set : (var * args) list }

type build = {
  action : action;
  output : Path.t;
  also : Path.t list;
  inputs : Path.t list;
  implicit : Path.t list;
  order_only : Path.t list;
}

let build ?(also = []) ?(implicit = []) ?(order_only = []) ?(set = []) rule
    ~output inputs =
  let set = List.map (fun (var, args) -> (var, List.concat args)) set in
  { action = Run { rule; set }; output; also; inputs; implicit; order_only }

let phony ~output inputs =
  { action = Phony; output; also = []; inputs; implicit = []; order_only = [] }

type error = Path of Path.t | Text of string

let pp_error ppf = function
  | Path path ->
      Format.fprintf ppf
        "ninja cannot take a path with a `|` or a line break in it: `%a`"
        Path.pp path
  | Text text ->
      Format.fprintf ppf
        "ninja cannot take a command with a line break in it: `%s`" text

(* Does not leave [to_string]. *)
exception Unwritable of error

(* Writing *)

let has_any characters = String.exists (String.contains characters)
let line_breaks = "\r\n"

let pp_escaped ~special ppf =
  String.iter (fun c ->
      if String.contains special c then Format.pp_print_char ppf '$';
      Format.pp_print_char ppf c)

(* In a `build` or a `default` line. *)
let pp_path ppf path =
  let text = Path.to_string path in
  if has_any ("|" ^ line_breaks) text then raise (Unwritable (Path path));
  pp_escaped ~special:"$ :" ppf text

(* After a `=`. *)
let pp_text ~quote ppf text =
  if has_any line_breaks text then raise (Unwritable (Text text));
  pp_escaped ~special:"$" ppf (quote text)

let pp_word ~quote ppf : word -> unit = function
  | Text text -> pp_text ~quote ppf text
  | Inputs -> Format.pp_print_string ppf "${in}"
  | Output -> Format.pp_print_string ppf "${out}"
  | Depfile -> Format.pp_print_string ppf "${out}.d"
  | Value var -> Format.fprintf ppf "${%s}" var

let pp_spaced pp =
  Format.pp_print_list ~pp_sep:(fun ppf () -> Format.pp_print_char ppf ' ') pp

(* For the shell, and for people. *)
let pp_command = pp_spaced (pp_word ~quote:Filename.quote)
let pp_description = pp_spaced (pp_word ~quote:Fun.id)

let pp_binding pp ppf (name, value) =
  Format.fprintf ppf "  %s = %a\n" name pp value

let is_depfile : word -> bool = function
  | Depfile -> true
  | Text _ | Inputs | Output | Value _ -> false

let pp_rule ppf { name; command; description; restat } =
  Format.fprintf ppf "\nrule %s\n" name;
  pp_binding pp_command ppf ("command", command);
  pp_binding pp_description ppf ("description", description);
  if List.exists is_depfile command then (
    pp_binding pp_command ppf ("depfile", [ Depfile ]);
    pp_binding Format.pp_print_string ppf ("deps", "gcc"));
  if restat then pp_binding Format.pp_print_string ppf ("restat", "1")

(* The paths of one kind, if there are any, after what tells the kind. *)
let pp_paths separator ppf = function
  | [] -> ()
  | paths -> Format.fprintf ppf "%s%a" separator (pp_spaced pp_path) paths

let pp_build ppf { action; output; also; inputs; implicit; order_only } =
  let name, set =
    match action with
    | Phony -> ("phony", [])
    | Run { rule; set } -> (rule.name, set)
  in
  Format.fprintf ppf "\nbuild %a%a: %s%a%a%a\n" pp_path output (pp_paths " | ")
    also name (pp_paths " ") inputs (pp_paths " | ") implicit (pp_paths " || ")
    order_only;
  List.iter (pp_binding pp_command ppf) set

let add_rule rules { action; _ } =
  match action with
  | Phony -> rules
  | Run { rule; _ } ->
      String.Map.update rule.name
        (function
          | Some other when other <> rule ->
              failwith "two rules of a ninja file have one name"
          | Some _ | None -> Some rule)
        rules

let pp_file ~comment ~required_version ~build_dir ~default ppf builds =
  let rules = List.fold ~init:String.Map.empty add_rule builds in
  Format.fprintf ppf "# %s\nninja_required_version = %s\nbuilddir = %a\n"
    comment required_version (pp_text ~quote:Fun.id) (Path.to_string build_dir);
  String.Map.iter (fun _ -> pp_rule ppf) rules;
  List.iter (pp_build ppf) builds;
  Format.fprintf ppf "\ndefault %a\n" pp_path default

let to_string ~comment ~required_version ~build_dir ~default builds =
  let pp = pp_file ~comment ~required_version ~build_dir ~default in
  match Format.asprintf "%a" pp builds with
  | text -> Ok text
  | exception Unwritable error -> Error error
