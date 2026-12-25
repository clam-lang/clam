module Node = Cst.Node
open Ast_intf.Types
open Cast
open Children

module Ty_basic = struct
  let keywords n = kid_tokens (fun _ -> true) n
end

module Path = struct
  let segments n = kid_tokens is_ident n
end

module Ty_name = struct
  let path n = child Cst.Path n
  let args n = child Cst.TypeArgs n |> Option.fold ~none:[] ~some:type_args
end

let members n =
  child Cst.MemberList n |> Option.fold ~none:[] ~some:(all_kids member_item)

module Ty_struct = struct
  let kind n =
    token_as
      (function
        | Token.Struct -> Some Struct | Token.Union -> Some Union | _ -> None)
      n

  let members = members
end

module Field = struct
  let name = ident
  let width n = n |> after [ Token.Colon ] |> first expr
end

module Member = struct
  let attributes = attributes
  let alignas = children Cst.Alignas
  let ty n = child Cst.Type n
  let fields = children Cst.Field
end

module Enumerator = struct
  let name = ident
  let attributes = attributes
  let value n = n |> after [ Token.Eq ] |> first expr
end

module Ty_enum = struct
  let underlying n = child Cst.Type n

  let enumerators n =
    child Cst.EnumeratorList n
    |> Option.fold ~none:[] ~some:(children Cst.Enumerator)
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

  let operand n = first_kid operand n
end

module Array_suffix = struct
  let bracket n =
    match (first_kid expr n, kid_token (fun k -> k = Token.Star) n) with
    | Some length, _ -> Fixed length
    | None, Some _ -> Inferred
    | None, None -> Slice
end

module Fn_suffix = struct
  let params = children Cst.Param
  let variadic = variadic
end

module Neutral_index = struct
  let expr n = first_kid expr n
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

  let groups n = all_kids group n

  (* A run of adjacent brackets, and the groups after it. *)
  let rec index_run = function
    | Group_index i :: rest ->
        let run, rest = index_run rest in
        (i :: run, rest)
    | (Group_args _ :: _ | []) as rest -> ([], rest)

  let rec as_type n =
    path n |> Option.map (fun p -> apply_type (Either_name p) (groups n))

  (* As for a type's suffixes: left to right, a run of brackets in C order. *)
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
  let specifier n =
    let specifiers = all_kids specifier n in
    let written = function
      | Spec_error _ -> false
      | Spec_basic _ | Spec_name _ | Spec_struct _ | Spec_enum _
      | Spec_enum_union _ | Spec_tag _ | Spec_typeof _ ->
          true
    in
    match List.find_opt written specifiers with
    | Some _ as s -> s
    | None -> ( match specifiers with first :: _ -> Some first | [] -> None)

  let suffixes n = all_kids suffix n

  type level = { suffix : suffix; qualifiers : Token.t list }

  let qualify qualifiers ty =
    match qualifiers with [] -> ty | _ :: _ -> Ty_qualified { qualifiers; ty }

  (* The qualifiers around the specifier, then each suffix with the
     qualifiers after it. *)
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
    let base, levels = kids n |> List.fold ~init:([], []) step in
    (base, List.rev levels)

  let array (suffix : array_suffix) elem =
    match Array_suffix.bracket suffix with
    | Slice -> Ty_slice { suffix; elem }
    | Inferred -> Ty_array { suffix; length = Length_inferred; elem }
    | Fixed e -> Ty_array { suffix; length = Length e; elem }

  (* A run of adjacent bracket suffixes, which ends after one that has
     qualifiers, and the levels after it. *)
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
     order: the first bracket of the run is the outermost array. *)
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

  let rec enumerators n =
    structure n |> Option.fold ~none:[] ~some:enumerators_in

  and enumerators_in = function
    | Ty_specifier (Spec_enum e) -> Ty_enum.enumerators e
    | Ty_specifier (Spec_struct s) -> enumerators_of (Ty_struct.members s)
    | Ty_specifier (Spec_enum_union u) ->
        enumerators_of (Ty_enum_union.members u)
    | Ty_specifier
        (Spec_basic _ | Spec_name _ | Spec_tag _ | Spec_typeof _ | Spec_error _)
    | Ty_function _ ->
        []
    | Ty_qualified { ty = inner; _ }
    | Ty_pointer { pointee = inner; _ }
    | Ty_optional { inner; _ }
    | Ty_array { elem = inner; _ }
    | Ty_slice { elem = inner; _ } ->
        enumerators_in inner

  and enumerators_of members =
    members
    |> List.concat_map (function
      | Member_fields m -> Member.ty m |> Option.fold ~none:[] ~some:enumerators
      | Member_static_assert _ | Member_error _ -> [])
end
