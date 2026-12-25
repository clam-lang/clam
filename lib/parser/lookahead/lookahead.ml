open Machinery

type shape = Type_only | Name_like | Call_like
type scanned = { stop : int; shape : shape }

let join a b =
  match (a, b) with
  | Type_only, (Type_only | Name_like | Call_like)
  | (Name_like | Call_like), Type_only ->
      Type_only
  | Call_like, (Name_like | Call_like) | Name_like, Call_like -> Call_like
  | Name_like, Name_like -> Name_like

let only_a_type stop = { stop; shape = Type_only }

let rec attributes st position =
  match (kind_at st position, kind_at st (position + 1)) with
  | Token.LBracket, Token.LBracket ->
      closing st position
      |> Option.and_then (fun close -> attributes st (close + 1))
  | _ -> Some position

(* The position after the brackets that open at a position, or the position
   itself when [opening] is not there. *)
let optional_group st position ~opening =
  if kind_at st position = opening then
    closing st position |> Option.map (fun close -> close + 1)
  else Some position

let rec path_end st position =
  match (kind_at st position, kind_at st (position + 1)) with
  | Token.ColonColon, Token.Ident _ -> path_end st (position + 2)
  | _ -> position

let at_qualifier st position =
  match kind_at st position with
  | Token.Const | Volatile | Restrict -> true
  | Atomic -> kind_at st (position + 1) <> Token.LParen
  | _ -> false

let rec qualifiers_end st position =
  if at_qualifier st position then qualifiers_end st (position + 1)
  else position

(* `xs[a..b]` is a slice of `xs`, so brackets with `..` directly inside
   them hold no array length. *)
let rec holds_range st position ~close =
  position < close
  &&
  match (kind_at st position, closing st position) with
  | Token.DotDot, _ -> true
  | _, Some inner -> holds_range st (inner + 1) ~close
  | _, None -> holds_range st (position + 1) ~close

(* At a `[`. *)
let array_suffix st position =
  match (kind_at st (position + 1), kind_at st (position + 2)) with
  | Token.RBracket, _ -> Some (only_a_type (position + 2))
  | Token.Star, Token.RBracket -> Some (only_a_type (position + 3))
  | _ ->
      closing st position
      |> Option.and_then (fun close ->
          if holds_range st (position + 1) ~close then None
          else Some { stop = close + 1; shape = Name_like })

(* A run of arithmetic type keywords. *)
let rec basic st position =
  match kind_at st position with
  | Token.Bitint ->
      optional_group st (position + 1) ~opening:Token.LParen
      |> Option.and_then (basic st)
  | k when basic_type_keyword k -> basic st (position + 1)
  | _ -> Some position

(* [depth] counts the types a type is inside, as the parser does. *)
let rec type_at st ~depth position =
  if depth >= max_depth then None
  else
    let start = qualifiers_end st position in
    match specifier st ~depth start with
    | None -> None
    | Some { stop; shape } ->
        let after = qualifiers_end st stop in
        let shape =
          if start > position || after > stop then Type_only else shape
        in
        suffixes st ~depth { stop = after; shape }

and specifier st ~depth position =
  match kind_at st position with
  | Token.Ident _ -> name st ~depth position
  | Struct | Union -> tagged st ~depth (position + 1) ~base:false
  | Enum -> enum st ~depth (position + 1)
  | Typeof | Typeof_unqual | Atomic ->
      optional_group st (position + 1) ~opening:Token.LParen
      |> Option.map only_a_type
  | k when basic_type_keyword k || k = Token.Bitint ->
      basic st position |> Option.map only_a_type
  | _ -> None

and name st ~depth position =
  let stop = path_end st (position + 1) in
  match kind_at st stop with
  | Token.Lt -> type_args st ~depth (stop + 1) |> Option.map only_a_type
  | _ -> Some { stop; shape = Name_like }

and enum st ~depth position =
  match kind_at st position with
  | Token.Union -> tagged st ~depth (position + 1) ~base:true
  | _ -> tagged st ~depth position ~base:true

(* After `struct`, `union`, `enum` or `enum union`: a tag, the type an enum
   is based on and a body, each of which may be missing. Which of them may
   come together is the parser's to say. *)
and tagged st ~depth position ~base =
  let tag =
    match kind_at st position with
    | Token.Ident _ -> path_end st (position + 1)
    | _ -> position
  in
  let based =
    match (base, kind_at st tag) with
    | true, Token.Colon ->
        type_at st ~depth:(depth + 1) (tag + 1)
        |> Option.map (fun { stop; shape = _ } -> stop)
    | (true | false), _ -> Some tag
  in
  based
  |> Option.and_then (optional_group st ~opening:Token.LBrace)
  |> Option.map only_a_type

(* After a `<` or a comma. *)
and type_args st ~depth position =
  let arg =
    match kind_at st position with
    | Token.Auto -> Some (position + 1)
    | _ ->
        type_at st ~depth:(depth + 1) position
        |> Option.map (fun { stop; shape = _ } -> stop)
  in
  match arg with
  | None -> None
  | Some stop -> (
      match kind_at st stop with
      | Token.Gt -> Some (stop + 1)
      | Token.Comma -> type_args st ~depth (stop + 1)
      | _ -> None)

and suffixes st ~depth ({ stop; shape } as scanned) =
  match (kind_at st stop, kind_at st (stop + 1)) with
  | (Token.Star | Token.Question), _ ->
      suffixes st ~depth (only_a_type (stop + 1))
  (* `T*??` cannot go on as an expression, as `p ?? q` does. *)
  | Token.QuestionQuestion, _ when shape = Type_only ->
      suffixes st ~depth (only_a_type (stop + 1))
  | Token.LBracket, _ -> suffix st ~depth ~shape (array_suffix st stop)
  | Token.LParen, Token.Star -> Some scanned
  | Token.LParen, _ ->
      params st ~depth stop
      |> Option.and_then (application_member st ~depth)
      |> suffix st ~depth ~shape
  | _ when at_qualifier st stop ->
      suffixes st ~depth (only_a_type (qualifiers_end st stop))
  | _ -> Some scanned

(* `f(a)::T` after a function suffix is a member of a functor application,
   which only a type could be. The parser reports it as not decided. *)
and application_member st ~depth ({ stop; shape = _ } as params) =
  match (kind_at st stop, kind_at st (stop + 1)) with
  | Token.ColonColon, Token.Ident _ ->
      name st ~depth (stop + 1)
      |> Option.map (fun { stop; shape = _ } -> only_a_type stop)
  | Token.ColonColon, _ -> Some (only_a_type (stop + 1))
  | _ -> Some params

and suffix st ~depth ~shape = function
  | None -> None
  | Some { stop; shape = added } ->
      suffixes st ~depth { stop; shape = join shape added }

(* At a `(`. *)
and params st ~depth position =
  match kind_at st (position + 1) with
  | Token.RParen -> Some { stop = position + 2; shape = Call_like }
  | _ -> params_from st ~depth (position + 1) Call_like

(* At a parameter. `...` comes last, after a parameter. *)
and params_from st ~depth position shape =
  match param st ~depth position with
  | None -> None
  | Some { stop; shape = added } -> (
      let shape = join shape added in
      match (kind_at st stop, kind_at st (stop + 1), kind_at st (stop + 2)) with
      | Token.RParen, _, _ -> Some { stop = stop + 1; shape }
      | Token.Comma, Token.Ellipsis, Token.RParen ->
          Some (only_a_type (stop + 3))
      | Token.Comma, _, _ -> params_from st ~depth (stop + 1) shape
      | _ -> None)

(* A parameter that is a bare type keeps the type's shape, as it could be an
   argument of a call. *)
and param st ~depth position =
  match attributes st position with
  | None -> None
  | Some start ->
      type_at st ~depth:(depth + 1) start
      |> Option.map (fun { stop; shape } ->
          match kind_at st stop with
          | Token.Ident _ -> only_a_type (stop + 1)
          | _ -> if start > position then only_a_type stop else { stop; shape })

let type_ st position = type_at st ~depth:0 position

let type_before st position ~stop =
  match type_ st position with
  | Some scanned when stop (kind_at st scanned.stop) -> Some scanned
  | Some _ | None -> None

(* At what follows the name of a function: parameters and then `{`. *)
let defines_function st position =
  match kind_at st position with
  | Token.LParen ->
      params st ~depth:0 position
      |> Option.fold ~none:false ~some:(fun { stop; shape = _ } ->
          kind_at st stop = Token.LBrace)
  | _ -> false

(* Two more beginnings are no expression, and are taken for declarations so
   that what is wrong with them is reported as that. `T xs[3];`: two names
   in a row, and C's array declarator. `T f(U x) {`: a function defined in a
   block, where a missing `}` before it puts every function after it. *)
let begins_declaration st position =
  match type_ st position with
  | None -> false
  | Some { stop; shape = _ } -> (
      match (kind_at st stop, kind_at st (stop + 1)) with
      | Token.Ident _, (Token.Eq | Token.Semi | Token.Comma) -> true
      | Token.Ident _, Token.LBracket -> is_ident (kind_at st (stop - 1))
      | Token.Ident _, Token.LParen -> defines_function st (stop + 1)
      | Token.Ident _, Token.Lt ->
          type_args st ~depth:0 (stop + 2)
          |> Option.fold ~none:false ~some:(defines_function st)
      | _ -> false)

type auto = Auto_seen | No_auto

let rec specifiers_end st position =
  match kind_at st position with
  | Token.Alignas ->
      let after = position + 1 in
      let stop = optional_group st after ~opening:Token.LParen in
      specifiers_end st (Option.value stop ~default:after)
  | k when storage_first k -> specifiers_end st (position + 1)
  | _ -> position

let names_variable st position =
  match (kind_at st position, kind_at st (position + 1)) with
  | Token.Ident _, (Token.Eq | Token.Semi | Token.Comma) -> true
  | _ -> false

let infers_type st position ~auto =
  let after = qualifiers_end st position in
  match (kind_at st after, auto) with
  | Token.Auto, (Auto_seen | No_auto) ->
      names_variable st (qualifiers_end st (specifiers_end st after))
  | _, Auto_seen -> names_variable st after
  | _, No_auto -> false
