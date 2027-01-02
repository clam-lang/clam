module Node = Cst.Node
module Diagnostic = Source.Diagnostic
module Span = Source.Span
module Offsets = Source.Offset.Map

let what_it_is : Named.deprecated_kind -> string = function
  | Entity Function -> "function"
  | Entity Variable -> "variable"
  | Entity Type -> "type"
  | Entity Constant -> "constant"
  | Module -> "module"
  | Functor -> "functor"
  | Module_type -> "module type"
  | Member -> "member"

let warning span ({ name; kind; says = { text } } : Named.deprecated) =
  Diagnostic.warning span ~label:"this is deprecated"
    ~notes:(Option.map (fun text -> Diagnostic.Note text) text |> Option.to_list)
    (Format.asprintf "use of deprecated %s `%s`" (what_it_is kind) name)

(* Each deprecated name with what [chosen] says of its site, by where it
   starts. *)
let deprecated_by_start names chosen =
  names
  |> List.fold_left
       (fun by_start ({ span; site; deprecated; _ } : Named.name) ->
         match deprecated with
         | Some deprecated when chosen site ->
             Offsets.add span.start (span, deprecated) by_start
         | Some _ | None -> by_start)
       Offsets.empty

let is_use : Named.site -> bool = function
  | Uses_here -> true
  | Declares_here _ -> false

let has_attribute node =
  Ast.attributes_in node |> Attributes.deprecated |> Option.is_some

(* The spans of the declarations that are deprecated, by their start. None is in
   another. [declared] has the names of some of them: the definition of `before`
   in a `.clm` has no attribute, if its declaration in the `.clmi` has it. *)
let deprecated_declarations file ~declared =
  let declares_deprecated node =
    Node.child_tokens node
    |> List.exists (fun ({ token; _ } : Node.token) ->
        Offsets.mem token.span.start declared)
  in
  let rec add spans node =
    if has_attribute node || declares_deprecated node then
      match Node.span node with
      | Some span -> Offsets.add span.start span spans
      | None -> spans
    else Node.child_nodes node |> List.fold_left add spans
  in
  add Offsets.empty (Ast.syntax file)

let is_in spans (span : Span.t) =
  Offsets.find_last_opt
    (fun start -> Source.Offset.compare start span.start <= 0)
    spans
  |> Option.exists (fun (_, (around : Span.t)) ->
      Source.Offset.compare span.start around.stop < 0)

let by_value filled =
  filled
  |> List.fold_left
       (fun by_start ({ value; member } : Named.deprecated_member_filled) ->
         Offsets.add value.start (value, member) by_start)
       Offsets.empty

let warnings file names ~filled =
  let uses = deprecated_by_start names is_use in
  let filled = by_value filled in
  if Offsets.is_empty uses && Offsets.is_empty filled then []
  else
    let declared = deprecated_by_start names (fun site -> not (is_use site)) in
    let declarations = deprecated_declarations file ~declared in
    let warnings_of found =
      Offsets.bindings found
      |> List.filter_map (fun (_, (span, deprecated)) ->
          if is_in declarations span then None
          else Some (warning span deprecated))
    in
    warnings_of uses @ warnings_of filled
