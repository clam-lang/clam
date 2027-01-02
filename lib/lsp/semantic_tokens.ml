module Types = Linol.Lsp.Types
module Token_type = Types.SemanticTokenTypes
module Modifier = Types.SemanticTokenModifiers

let token_types : Token_type.t list =
  [
    Namespace;
    Interface;
    Type;
    Function;
    Parameter;
    Variable;
    EnumMember;
    Property;
  ]

let legend_modifiers : Modifier.t list =
  [ Declaration; Readonly; Abstract; DefaultLibrary ]

let legend =
  let name = function
    | `String name -> name
    | _ -> failwith "a name of the protocol that is no string"
  in
  Types.SemanticTokensLegend.create
    ~tokenTypes:
      (List.map (fun type_ -> name (Token_type.yojson_of_t type_)) token_types)
    ~tokenModifiers:
      (List.map
         (fun modifier -> name (Modifier.yojson_of_t modifier))
         legend_modifiers)

let index_in legend item =
  match List.find_index (( = ) item) legend with
  | Some index -> index
  | None -> failwith "a semantic token that the legend does not have"

let token_type : Semantic.Name_kinds.kind -> Token_type.t = function
  | Module | Functor -> Namespace
  | Module_type -> Interface
  | Type -> Type
  | Function -> Function
  | Parameter -> Parameter
  | Variable | Constant -> Variable
  | Enumerator -> EnumMember
  | Member -> Property

let protocol_modifier : Semantic.Name_kinds.modifier -> Modifier.t = function
  | Readonly -> Readonly
  | Abstract -> Abstract
  | In_system_header -> DefaultLibrary

let modifiers_of ({ modifiers; site; _ } : Semantic.Name_kinds.t) =
  let others = List.map protocol_modifier modifiers in
  match site with
  | Declares_here _ -> Modifier.Declaration :: others
  | Uses_here -> others

(* Where the token before a token starts, which its place is counted from. *)
type previous = { line : int; start : Source.Offset.t }

(* The characters are counted from the token before in the same line, and not
   from the start of the line each time: a long line can have many names. *)
let encode positions previous
    ({ span; kind; _ } as name : Semantic.Name_kinds.t) =
  let line = Text_pos.line positions span.start in
  if Text_pos.line positions span.stop <> line then (previous, [])
  else
    let characters =
      if line = previous.line then
        Text_pos.length positions (Source.Span.make previous.start span.start)
      else (Text_pos.range positions span).start.character
    in
    let bits =
      List.fold_left
        (fun bits modifier ->
          bits lor (1 lsl index_in legend_modifiers modifier))
        0 (modifiers_of name)
    in
    ( { line; start = span.start },
      [
        line - previous.line;
        characters;
        Text_pos.length positions span;
        index_in token_types (token_type kind);
        bits;
      ] )

let of_file workspace (doc : Document.t) =
  let _, tokens =
    Semantic.Name_kinds.in_file workspace (Document.path doc)
    |> List.fold_left_map (encode doc.positions)
         { line = 0; start = Source.Offset.start_of_file }
  in
  Types.SemanticTokens.create ~data:(Array.of_list (List.concat tokens)) ()
