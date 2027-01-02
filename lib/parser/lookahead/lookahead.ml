open Machinery
open Type_ahead

type scanned = { stop : int; shape : shape }

(* With nothing after it, `a *` is no expression. *)
let shape_at_end = function Shape shape -> shape | Awaits_operand -> Type_only

(* The shape of a type made of two parts, as `f(x)` of `f` and `x`. If one part
   can only be a type, so can the whole: `f(int)` is no call. *)
let join a b =
  match (a, b) with
  | Type_only, (Type_only | Name_like | Call_like | Operator_like)
  | (Name_like | Call_like | Operator_like), Type_only ->
      Type_only
  | Operator_like, (Name_like | Call_like | Operator_like)
  | (Name_like | Call_like), Operator_like ->
      Operator_like
  | Call_like, (Name_like | Call_like) | Name_like, Call_like -> Call_like
  | Name_like, Name_like -> Name_like

(* The functions below each take the position where something may start. They
   give the position after it, or [None] when what is there cannot be a part of
   a type. *)

let only_a_type stop = { stop; reading = Shape Type_only }

let rec attributes_end st position =
  match (kind_at st position, kind_at st (position + 1)) with
  | Token.LBracket, Token.LBracket ->
      closing st position
      |> Option.and_then (fun close -> attributes_end st (close + 1))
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
          else Some { stop = close + 1; reading = Shape Name_like })

(* A run of arithmetic type keywords, as `unsigned long`. *)
let rec basic st position =
  match kind_at st position with
  | Token.Bitint ->
      optional_group st (position + 1) ~opening:Token.LParen
      |> Option.and_then (basic st)
  | k when basic_type_keyword k -> basic st (position + 1)
  | _ -> Some position

(* [depth] counts the types a type is inside, as the parser does. What is too deep
   here is so for the parser too, which reports it, so it may be remembered. *)
let rec type_at st ~depth position =
  if depth >= max_depth then None
  else
    Type_ahead.scan_once (types_ahead st) position @@ fun () ->
    let start = qualifiers_end st position in
    match specifier st ~depth start with
    | None -> None
    | Some { stop; reading } ->
        let after = qualifiers_end st stop in
        let reading =
          if start > position || after > stop then Shape Type_only else reading
        in
        suffixes st ~depth { stop = after; reading }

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
  | Token.Lt -> type_args st ~depth (stop + 1) Name_like
  | _ -> Some { stop; reading = Shape Name_like }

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
        |> Option.map (fun { stop; reading = _ } -> stop)
    | (true | false), _ -> Some tag
  in
  based
  |> Option.and_then (optional_group st ~opening:Token.LBrace)
  |> Option.map only_a_type

(* After a `<` or a comma. [shape] is that of what comes before. `a < b > (c)` can
   be two comparisons. *)
and type_args st ~depth position shape =
  let arg =
    match kind_at st position with
    | Token.Auto -> Some (only_a_type (position + 1))
    | _ -> type_at st ~depth:(depth + 1) position
  in
  match arg with
  | None -> None
  | Some { stop; reading } -> (
      let shape = join shape (shape_at_end reading) in
      match kind_at st stop with
      | Token.Gt ->
          let reading =
            match shape with
            | Type_only -> Shape Type_only
            | Name_like | Call_like | Operator_like -> Awaits_operand
          in
          Some { stop = stop + 1; reading }
      | Token.Comma -> type_args st ~depth (stop + 1) shape
      | _ -> None)

(* What follows a type and makes another of it, one suffix at a time. For
   `T(a)[2]* x` the type grows like this:

     T           stop 1   Name_like
     T(a)        stop 4   Call_like
     T(a)[2]     stop 7   Call_like
     T(a)[2]*    stop 8   Awaits_operand
     `x` is no suffix, so this is the type

   A `(b)` after that `*` is a parameter, and also the operand that it waits for:

     a           stop 1   Name_like
     a *         stop 2   Awaits_operand
     a * (b)     stop 5   Operator_like

   A suffix that starts and goes wrong, as the `(1)` of `f(1)`, makes the whole
   no type, and not a shorter one. *)
and suffixes st ~depth ({ stop; reading } as part) =
  match (kind_at st stop, kind_at st (stop + 1)) with
  | Token.Star, _ ->
      let reading =
        match reading with
        | Shape Type_only -> Shape Type_only
        | Shape (Name_like | Call_like | Operator_like) | Awaits_operand ->
            Awaits_operand
      in
      suffixes st ~depth { stop = stop + 1; reading }
  | Token.Question, _ -> suffixes st ~depth (only_a_type (stop + 1))
  (* `T*??` cannot go on as an expression, as `p ?? q` does. *)
  | Token.QuestionQuestion, _ when shape_at_end reading = Type_only ->
      suffixes st ~depth (only_a_type (stop + 1))
  | Token.LBracket, _ ->
      array_suffix st stop |> suffix st ~depth (shape_at_end reading)
  | Token.LParen, Token.Star -> Some part
  | Token.LParen, next ->
      let before =
        match reading with
        | Shape shape -> shape
        | Awaits_operand when next = Token.RParen -> Type_only
        | Awaits_operand -> Operator_like
      in
      params st ~depth stop
      |> Option.and_then (application_member st ~depth)
      |> suffix st ~depth before
  | _ when at_qualifier st stop ->
      suffixes st ~depth (only_a_type (qualifiers_end st stop))
  | _ -> Some part

(* `f(a)::T` after a function suffix is a member of a functor application,
   which only a type could be. The parser reports it. *)
and application_member st ~depth ({ stop; reading = _ } as params) =
  match (kind_at st stop, kind_at st (stop + 1)) with
  | Token.ColonColon, Token.Ident _ ->
      name st ~depth (stop + 1)
      |> Option.map (fun { stop; reading = _ } -> only_a_type stop)
  | Token.ColonColon, _ -> Some (only_a_type (stop + 1))
  | _ -> Some params

(* [before] is the shape of what the suffix comes after. *)
and suffix st ~depth before = function
  | None -> None
  | Some { stop; reading } ->
      let reading = Shape (join before (shape_at_end reading)) in
      suffixes st ~depth { stop; reading }

(* At a `(`: parameters, up to and with the `)`, and the attributes after it.
   Those only follow the parameters of a type. *)
and params st ~depth position =
  (match kind_at st (position + 1) with
    | Token.RParen -> Some { stop = position + 2; reading = Shape Call_like }
    | _ -> params_from st ~depth (position + 1) Call_like)
  |> Option.and_then (fun ({ stop; reading = _ } as params) ->
      attributes_end st stop
      |> Option.map (fun after ->
          if after > stop then only_a_type after else params))

(* At a parameter. `...` comes last, after a parameter. *)
and params_from st ~depth position shape =
  match param st ~depth position with
  | None -> None
  | Some { stop; reading } -> (
      let shape = join shape (shape_at_end reading) in
      match (kind_at st stop, kind_at st (stop + 1), kind_at st (stop + 2)) with
      | Token.RParen, _, _ -> Some { stop = stop + 1; reading = Shape shape }
      | Token.Comma, Token.Ellipsis, Token.RParen ->
          Some (only_a_type (stop + 3))
      | Token.Comma, _, _ -> params_from st ~depth (stop + 1) shape
      | _ -> None)

(* A parameter that is a bare type keeps the type's shape, as it could be an
   argument of a call. So could `b * c`, which as a parameter has the name `c`. *)
and param st ~depth position =
  match attributes_end st position with
  | None -> None
  | Some start ->
      type_at st ~depth:(depth + 1) start
      |> Option.map (fun ({ stop; reading } as part) ->
          let has_attributes = start > position in
          match (kind_at st stop, reading) with
          | Token.Ident _, Awaits_operand when not has_attributes ->
              { stop = stop + 1; reading = Shape Operator_like }
          | Token.Ident _, _ -> only_a_type (stop + 1)
          | _ -> if has_attributes then only_a_type stop else part)

let type_ st position : scanned option =
  type_at st ~depth:0 position
  |> Option.map (fun { stop; reading } : scanned ->
      { stop; shape = shape_at_end reading })

let type_before st position ~stop =
  match type_ st position with
  | Some scanned when stop (kind_at st scanned.stop) -> Some scanned
  | Some _ | None -> None

(* At what follows the name of a function: parameters and then `{`. *)
let defines_function st position =
  match kind_at st position with
  | Token.LParen ->
      params st ~depth:0 position
      |> Option.fold ~none:false ~some:(fun { stop; reading = _ } ->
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
          type_args st ~depth:0 (stop + 2) Name_like
          |> Option.fold ~none:false ~some:(fun { stop; reading = _ } ->
              defines_function st stop)
      | _ -> false)

(* Storage classes, `alignas` and qualifiers can come in any order around it. *)
let infers_type st position =
  let rec scan position ~has_auto =
    match kind_at st position with
    | Token.Auto -> scan (position + 1) ~has_auto:true
    | Alignas ->
        optional_group st (position + 1) ~opening:Token.LParen
        |> Option.fold ~none:false ~some:(scan ~has_auto)
    | k when storage_first k || at_qualifier st position ->
        scan (position + 1) ~has_auto
    | Ident _ -> (
        has_auto
        &&
        match kind_at st (position + 1) with
        | Token.Eq | Semi | Comma -> true
        | _ -> false)
    | _ -> false
  in
  scan position ~has_auto:false
