open Ast

type t = {
  span : Source.Span.t;
  referent : Named.referent;
  site : Named.site;
  bound_in : Modules.t option;
}

(* What a token stands for, as a name of the table does. *)
type stands_for = {
  referent : Named.referent;
  site : Named.site;
  bound_in : Modules.t option;
}

let is_within ({ start; stop } : Source.Span.t) (token : Token.t) =
  Source.Offset.compare start token.span.start <= 0
  && Source.Offset.compare token.span.stop stop <= 0

let is_in node token = span node |> Option.exists (fun at -> is_within at token)

let is_in_ascription decl token =
  Module_decl.ascription decl
  |> Option.exists (fun ascription -> is_in ascription token)

(* What the phases noted that the token stands for, and whether it declares
   that: the member of `x` in `copy.x`, `.x = 1` and `struct { int x; }`, the
   variable of `copy` in `auto copy = *p;` and `copy.x`, the function of `sum` in
   `int sum(Point* p);`, the module of `shape` and the function of `sum` in
   `shape::sum(p)`, in a function and in a type, the functor of `cell` in
   `module a = cell(ints);` and in [module cell(elem : Ord) { }], the module of
   `a` in the first and of `elem` in the second, and the module type of `Ord`
   in `module type Ord { type Key; }`. A name of a `using` can stand for an
   entity, a module and a module type at once. *)
let noted (analysis : Driver.analysis) (token : Token.t) =
  Named.at (Lazy.force analysis.root.named) token.span.start
  |> List.filter_map
       (fun ({ span; referent; site; bound_in; _ } : Named.name) ->
         if Source.Span.equal span token.span then
           Some { referent; site; bound_in }
         else None)

let is_in_body decl token =
  match Module_decl.form decl with
  | Some (Module_with_body body | Functor_with_body { body; _ }) ->
      is_in body token
  | Some (Functor_declared _ | Module_bound _ | Module_declared) | None -> false

(* The module that a declaration names, at a word of it other than its name:
   `#include` and `"shape"` in [module shape = #include "shape";]. It is what
   the name of the declaration was noted as, and nothing at a word in the
   braces of a body, in its module type, or in a path, as `b` in
   `module c = b;`, which stands for what `Modules` noted that it names. The
   word uses the module: only the name can declare it. *)
let in_module_declaration (analysis : Driver.analysis) (at : Cst.Node.token) =
  match List.find_map Ast.decl (Cst.Node.token_ancestors at) with
  | Some (Decl_module decl)
    when not
           (is_in_body decl at.token
           || is_in_ascription decl at.token
           || Option.is_some (Ast.path at.owner)) ->
      Module_decl.name decl
      |> Option.fold ~none:[] ~some:(noted analysis)
      |> List.map (fun ({ referent; _ } : stands_for) ->
          { referent; site = Named.Uses_here; bound_in = None })
  | Some
      ( Decl_module _ | Decl_type _ | Decl_var _ | Decl_fn _
      | Decl_static_assert _ | Decl_macro _ | Decl_attr _ | Decl_module_type _
      | Decl_using _ | Decl_error _ )
  | None ->
      []

let referents analysis (at : Cst.Node.token) =
  match noted analysis at.token with
  | [] -> in_module_declaration analysis at
  | noted -> noted

(* The token that has the byte at [offset] in it, with what it stands for. *)
let covering (analysis : Driver.analysis) offset =
  Cst.Node.token_at_offset offset (Ast.syntax analysis.root.tree)
  |> Option.and_then (fun (at : Cst.Node.token) ->
      match referents analysis at with [] -> None | found -> Some (at, found))

(* The name that ends at [offset], with what it stands for. *)
let name_ending_at analysis offset =
  if Source.Offset.compare offset Source.Offset.start_of_file > 0 then
    match covering analysis (Source.Offset.add offset (-1)) with
    | Some ((at, _) as found)
      when Option.is_some (Token.name at.token)
           && Source.Offset.equal at.token.span.stop offset ->
        Some found
    | Some _ | None -> None
  else None

(* A name at [offset] comes first, then a name that ends there, and then a word
   at [offset] that is no name. So in `module cell(elem : Any) : Cell;` the
   offset of the `;` gives `Cell`, though the `;` stands for `cell`, and the
   offset of `#include` in [module shape = #include "shape";] gives `shape`. *)
let token_at analysis offset =
  match covering analysis offset with
  | Some ((at, _) as found) when Option.is_some (Token.name at.token) ->
      Some found
  | Some found ->
      Some (Option.value (name_ending_at analysis offset) ~default:found)
  | None -> name_ending_at analysis offset

let at analysis offset =
  match token_at analysis offset with
  | Some ((at : Cst.Node.token), found) ->
      List.map
        (fun ({ referent; site; bound_in } : stands_for) ->
          { span = at.token.span; referent; site; bound_in })
        found
  | None -> []

let word_at analysis offset =
  token_at analysis offset
  |> Option.and_then (fun ((at : Cst.Node.token), _) -> Token.name at.token)

type spelled_name = { word : string; name : t }

(* Each name in the root whose spelling [wanted] is true for, with what it
   stands for. Only a token that is spelled as a name can be one: `#include`
   stands for a module in [module shape = #include "shape";], and is no name. *)
let names_spelled (analysis : Driver.analysis) wanted =
  let stands_for (other : Cst.Node.token) =
    match Token.name other.token with
    | Some word when wanted word ->
        referents analysis other
        |> List.map (fun ({ referent; site; bound_in } : stands_for) ->
            {
              word;
              name = { span = other.token.span; referent; site; bound_in };
            })
    | Some _ | None -> []
  in
  Cst.Node.tokens (Ast.syntax analysis.root.tree) |> List.concat_map stands_for

let spelled analysis word =
  names_spelled analysis (String.equal word)
  |> List.map (fun { name; _ } -> name)

let all analysis = names_spelled analysis (fun _ -> true)
