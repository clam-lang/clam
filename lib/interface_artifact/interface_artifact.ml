(* Each string is added with its length before it, each item of a list with a tag
   before it, and the end of the list as another tag, so that two different values
   never give the same bytes. *)
module Hash_input = struct
  let create () = Buffer.create 256

  let add_string t text =
    Buffer.add_string t (string_of_int (String.length text));
    Buffer.add_char t ':';
    Buffer.add_string t text

  let add_int t n = add_string t (string_of_int n)
  let add_tag t tag = Buffer.add_char t tag

  let add_list t add items =
    let add_item item =
      add_tag t '+';
      add t item
    in
    List.iter add_item items;
    add_tag t '.'

  let digest t = Digest.string (Buffer.contents t)
end

module Fingerprint = struct
  type t = Digest.t

  let equal = Digest.equal
  let add hash t = Hash_input.add_string hash (Digest.to_hex t)

  let of_headers : (C_headers.header_module, string list) result -> t = function
    | Ok { digest; _ } -> digest
    | Error errors ->
        let hash = Hash_input.create () in
        Hash_input.add_list hash Hash_input.add_string errors;
        Hash_input.digest hash
end

type options = {
  project_root : Path.t;
  include_paths : Path.t list;
  defines : string list;
  constexpr_steps : int;
  constexpr_depth : int;
}

type found =
  | Module of { module_id : Symbol.Module_id.t; fingerprint : Fingerprint.t }
  | No_module
  | Headers of Fingerprint.t

type include_ = { written : Modules.file; found : found }

type inputs = {
  text : Fingerprint.t;
  options : options;
  module_id : Symbol.Module_id.t;
  origin : Symbol.Body_id.origin;
  includes : include_ list;
}

type constexpr = { uses : Resolve.t; checked : Check.constexpr_functions }

type contents = {
  names : Modules.t;
  types : Interface.t;
  names_outside_functions : Named.name list;
  applications : Interface.application list;
  included_modules : Symbol.Module_id.t list;
  externs : Externs.seen;
  constexpr : constexpr;
  has_deprecated : bool;
  diagnostics : Source.Diagnostic.t list;
}

type t = { inputs : inputs; fingerprint : Fingerprint.t; contents : contents }

let add_path hash path = Hash_input.add_string hash (Path.to_string path)

let add_options hash
    { project_root; include_paths; defines; constexpr_steps; constexpr_depth } =
  add_path hash project_root;
  Hash_input.add_list hash add_path include_paths;
  Hash_input.add_list hash Hash_input.add_string defines;
  Hash_input.add_int hash constexpr_steps;
  Hash_input.add_int hash constexpr_depth

let add_written hash : Modules.file -> unit = function
  | Module (Beside name) ->
      Hash_input.add_tag hash 'b';
      Hash_input.add_string hash name
  | Module (In_include_paths name) ->
      Hash_input.add_tag hash 'i';
      Hash_input.add_string hash name
  | Headers names ->
      Hash_input.add_tag hash 'h';
      Hash_input.add_list hash Hash_input.add_string names

let add_found hash = function
  | Module { module_id; fingerprint } ->
      Hash_input.add_tag hash 'm';
      Hash_input.add_string hash (Symbol.Module_id.text module_id);
      Fingerprint.add hash fingerprint
  | No_module -> Hash_input.add_tag hash 'n'
  | Headers fingerprint ->
      Hash_input.add_tag hash 'h';
      Fingerprint.add hash fingerprint

let add_include hash { written; found } =
  add_written hash written;
  add_found hash found

let add_origin hash : Symbol.Body_id.origin -> unit = function
  | Interface -> Hash_input.add_tag hash 'i'
  | Implementation -> Hash_input.add_tag hash 'c'

let fingerprint { text; options; module_id; origin; includes } =
  let hash = Hash_input.create () in
  Fingerprint.add hash text;
  add_options hash options;
  Hash_input.add_string hash (Symbol.Module_id.text module_id);
  add_origin hash origin;
  Hash_input.add_list hash add_include includes;
  Hash_input.digest hash

let make inputs contents =
  { inputs; fingerprint = fingerprint inputs; contents }

let text_fingerprint = Digest.string

let found_equal a b =
  match (a, b) with
  | Module a, Module b ->
      Symbol.Module_id.equal a.module_id b.module_id
      && Fingerprint.equal a.fingerprint b.fingerprint
  | No_module, No_module -> true
  | Headers a, Headers b -> Fingerprint.equal a b
  | (Module _ | No_module | Headers _), _ -> false

let options_equal a b =
  Path.equal a.project_root b.project_root
  && List.equal Path.equal a.include_paths b.include_paths
  && List.equal String.equal a.defines b.defines
  && Int.equal a.constexpr_steps b.constexpr_steps
  && Int.equal a.constexpr_depth b.constexpr_depth

let origin_equal (a : Symbol.Body_id.origin) (b : Symbol.Body_id.origin) =
  match (a, b) with
  | Interface, Interface | Implementation, Implementation -> true
  | (Interface | Implementation), _ -> false

let made_from { inputs; _ } options module_id origin ~text =
  Symbol.Module_id.equal inputs.module_id module_id
  && origin_equal inputs.origin origin
  && options_equal inputs.options options
  && Fingerprint.equal inputs.text (text_fingerprint text)

module Store = struct
  type artifact = t
  type entry = { artifact : artifact; tree : Ast.file }
  type t = { mutable entries : entry Path.Map.t }

  let create () = { entries = Path.Map.empty }
  let find t path = Path.Map.find_opt path t.entries
  let add t path entry = t.entries <- Path.Map.add path entry t.entries
end
