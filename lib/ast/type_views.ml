module Node = Cst.Node
open Ast_intf.Types
open Cast
open Children

module Ty_basic = struct
  let keywords n = child_tokens (fun _ -> true) n
end

module Path = struct
  let segments n = child_tokens is_ident n
end

module Ty_name = struct
  let path n = child Cst.Path n
  let args n = within Cst.TypeArgs type_args n
end

let members n = within Cst.MemberList (child_views member_item) n

module Ty_struct = struct
  let kind n =
    token_as
      (function
        | Token.Struct -> Some Struct | Token.Union -> Some Union | _ -> None)
      n

  let members = members
end

module Member_declarator = struct
  let name = ident
  let width n = n |> after Token.Colon |> first expr
end

module Member = struct
  let attributes = attributes
  let alignas = children Cst.Alignas
  let ty n = child Cst.Type n
  let declarators = children Cst.MemberDeclarator
end

module Enumerator = struct
  let name = ident
  let attributes = attributes
  let value n = n |> after Token.Eq |> first expr
end

module Ty_enum = struct
  let underlying n = child Cst.Type n
  let enumerators n = within Cst.EnumeratorList (children Cst.Enumerator) n
end

module Ty_enum_union = struct
  let underlying n = child Cst.Type n
  let members = members
end

module Ty_tag = struct
  let kind n =
    token_as
      (function
        | Token.Struct -> Some Tag_struct
        | Token.Union -> Some Tag_union
        | Token.Enum -> Some Tag_enum
        | _ -> None)
      n

  let path n = child Cst.Path n
end

module Ty_typeof = struct
  let kind n =
    token_as
      (function
        | Token.Typeof -> Some Typeof
        | Token.Typeof_unqual -> Some Typeof_unqual
        | _ -> None)
      n

  let operand n = first_child_view operand n
end

module Array_suffix = struct
  let bracket n =
    match
      (first_child_view expr n, child_token (fun k -> k = Token.Star) n)
    with
    | Some length, _ -> Fixed length
    | None, Some _ -> Inferred
    | None, None -> Slice
end

module Fn_suffix = struct
  let params = children Cst.Param
  let variadic = variadic
end

module Neutral_index = struct
  let expr n = first_child_view expr n
end

module Neutral_args = struct
  let args = children Cst.TypeOrExpr
end

module Type_or_expr = struct
  let path n = child Cst.Path n

  let group c =
    match of_kind Cst.NeutralIndex c with
    | Some index -> Some (Group_index index)
    | None ->
        of_kind Cst.NeutralArgs c |> Option.map (fun args -> Group_args args)

  let groups n = child_views group n

  (* A run of adjacent brackets, and the groups after it: `[2]` and `[3]`, then
     `(y)`, for the groups of `x[2][3](y)`. *)
  let rec index_run = function
    | Group_index i :: rest ->
        let run, rest = index_run rest in
        (i :: run, rest)
    | (Group_args _ :: _ | []) as rest -> ([], rest)

  let rec as_type n =
    path n |> Option.map (fun p -> apply_type (Either_name p) (groups n))

  (* As for the suffixes of a type: from left to right, but a run of brackets is
     in C's order. For `x[2][3](y)`:

       `x`         a name
       `[2][3]`    array of 2 of array of 3 of x, folded from the right
       `(y)`       function that takes a y and returns that *)
  and apply_type ty = function
    | [] -> ty
    | Group_index _ :: _ as groups ->
        let run, rest = index_run groups in
        let array i elem =
          Either_array { length = Neutral_index.expr i; elem }
        in
        apply_type (List.fold_right array run ty) rest
    | Group_args args :: rest ->
        let params = List.filter_map as_type (Neutral_args.args args) in
        apply_type (Either_function { result = ty; params }) rest

  (* The expression is a new tree, made of the parts of this one. Each group is
     wrapped around what is before it. For `f(x)[3]`:

       TypeOrExpr               EIndex
         Path 'f'                 ECall
         NeutralArgs                EPath
           '('                        Path 'f'
           TypeOrExpr               ArgList
             Path 'x'                 '('
           ')'                        EPath
         NeutralIndex                   Path 'x'
           '['                        ')'
           ELit '3'               '['
           ']'                    ELit '3'
                                  ']' *)
  let tree kind children : Cst.t = { kind; children }

  let rec expr_tree (n : Cst.t) =
    match n.children with
    | first :: groups ->
        List.fold ~init:(tree Cst.EPath [ first ]) apply_expr groups
    | [] -> tree Cst.EPath []

  and apply_expr e : Cst.child -> Cst.t = function
    | Tree { kind = NeutralIndex; children } ->
        tree Cst.EIndex (Tree e :: children)
    | Tree { kind = NeutralArgs; children } ->
        let args = tree Cst.ArgList (List.map argument children) in
        tree Cst.ECall [ Tree e; Tree args ]
    | Tree _ | Token _ -> failwith "what follows the path is not a group"

  and argument : Cst.child -> Cst.child = function
    | Tree ({ kind = TypeOrExpr; _ } as n) -> Tree (expr_tree n)
    | (Tree _ | Token _) as other -> other

  let as_expr n =
    path n
    |> Option.and_then (fun _ -> expr (Node.root (expr_tree (syntax n).green)))
end

module Type = struct
  (* An `ErrorTree` can stand beside the specifier, as the `??` of `int?? x;`,
     so a specifier that was read is preferred to it. *)
  let specifier n =
    let specifiers = child_views specifier n in
    let written = function
      | Spec_error _ -> false
      | Spec_basic _ | Spec_name _ | Spec_struct _ | Spec_enum _
      | Spec_enum_union _ | Spec_tag _ | Spec_typeof _ ->
          true
    in
    match List.find_opt written specifiers with
    | Some _ as s -> s
    | None -> ( match specifiers with first :: _ -> Some first | [] -> None)

  (* The structure is found in two steps. [levels] puts each qualifier with what
     it is on, and [apply] then builds the type from the inside out. For
     `const int[3][4]* const?`:

       [levels]   base     const
                  levels   [3]    [4]    * const    ?

       [apply]    const int
                  array of 3 of array of 4 of that     a run of brackets
                  const pointer to that
                  optional of that *)

  (* A suffix and the qualifiers after it. *)
  type level = { suffix : suffix; qualifiers : Token.t list }

  let qualify qualifiers ty =
    match qualifiers with [] -> ty | _ :: _ -> Ty_qualified { qualifiers; ty }

  (* The qualifiers around the specifier, then each suffix with the qualifiers
     after it. Those before the first suffix are all on the specifier, so
     `const char*` and `char const*` give the same. [step] has the last suffix
     first, as that is the one that a qualifier is added to. *)
  let levels n =
    let add q levels =
      match levels with
      | [] -> []
      | l :: rest -> { l with qualifiers = l.qualifiers @ [ q ] } :: rest
    in
    let step (base, levels) = function
      | Node.Token (t : Node.token) when is_qualifier t.token.kind -> (
          match levels with
          | [] -> (base @ [ t.token ], [])
          | _ :: _ -> (base, add t.token levels))
      | Node.Token _ -> (base, levels)
      | Node.Node c -> (
          match suffix c with
          | Some suffix -> (base, { suffix; qualifiers = [] } :: levels)
          | None -> (base, levels))
    in
    let base, levels = elements n |> List.fold ~init:([], []) step in
    (base, List.rev levels)

  let array (suffix : array_suffix) elem =
    match Array_suffix.bracket suffix with
    | Slice -> Ty_slice { suffix; elem }
    | Inferred -> Ty_array { suffix; length = Length_inferred; elem }
    | Fixed e -> Ty_array { suffix; length = Length e; elem }

  (* A run of adjacent bracket suffixes, and the levels after it. The run ends
     after one that has qualifiers, and they are on the whole of it: in
     `int[3][4] const` the `const` is on the array of 3. *)
  type array_run = {
    arrays : array_suffix list;
    run_qualifiers : Token.t list;
    after : level list;
  }

  let rec array_run = function
    | { suffix = Suffix_array a; qualifiers = [] } :: rest ->
        let run = array_run rest in
        { run with arrays = a :: run.arrays }
    | { suffix = Suffix_array a; qualifiers = _ :: _ as run_qualifiers }
      :: after ->
        { arrays = [ a ]; run_qualifiers; after }
    | ( []
      | { suffix = Suffix_pointer _ | Suffix_optional _ | Suffix_fn _; _ } :: _
        ) as after ->
        { arrays = []; run_qualifiers = []; after }

  (* Suffixes apply left to right, except that a run of brackets is in C
     order: the first bracket of the run is the outermost array. That is why a
     run is folded from the right. *)
  let rec apply ty = function
    | [] -> ty
    | { suffix = Suffix_array _; _ } :: _ as levels ->
        let { arrays; run_qualifiers; after } = array_run levels in
        apply (qualify run_qualifiers (List.fold_right array arrays ty)) after
    | { suffix = Suffix_pointer suffix; qualifiers } :: rest ->
        apply (qualify qualifiers (Ty_pointer { suffix; pointee = ty })) rest
    | { suffix = Suffix_optional suffix; qualifiers } :: rest ->
        apply (qualify qualifiers (Ty_optional { suffix; inner = ty })) rest
    | { suffix = Suffix_fn suffix; qualifiers } :: rest ->
        apply (qualify qualifiers (Ty_function { suffix; result = ty })) rest

  let structure n =
    specifier n
    |> Option.map @@ fun s ->
       let base, levels = levels n in
       apply (qualify base (Ty_specifier s)) levels

  (* This goes through a type for as long as what is inside it is in the same
     scope: from `enum { A }*[]` to its body, and into the members of a
     `struct`. A function type is not entered. In C the names of an `enum`
     in its parameters are not declared outside it. *)
  let rec enumerators n =
    structure n |> Option.fold ~none:[] ~some:enumerators_in

  and enumerators_in = function
    | Ty_specifier (Spec_enum e) -> Ty_enum.enumerators e
    | Ty_specifier (Spec_struct s) -> enumerators_of (Ty_struct.members s)
    | Ty_specifier (Spec_enum_union u) ->
        enumerators_of (Ty_enum_union.members u)
    | Ty_specifier
        (Spec_basic _ | Spec_name _ | Spec_tag _ | Spec_typeof _ | Spec_error _)
      ->
        []
    | Ty_function { result = inner; _ }
    | Ty_qualified { ty = inner; _ }
    | Ty_pointer { pointee = inner; _ }
    | Ty_optional { inner; _ }
    | Ty_array { elem = inner; _ }
    | Ty_slice { elem = inner; _ } ->
        enumerators_in inner

  and enumerators_of members =
    members
    |> List.concat_map (function
      | Member_declaration m ->
          Member.ty m |> Option.fold ~none:[] ~some:enumerators
      | Member_static_assert _ | Member_error _ -> [])
end
