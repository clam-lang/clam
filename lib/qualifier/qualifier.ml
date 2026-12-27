type constness = Mutable | Const
type volatility = Stable | Volatile
type access = { constness : constness; volatility : volatility }
type aliasing = May_alias | Restrict
type qualifiers = { access : access; aliasing : aliasing }

let full_access = { constness = Mutable; volatility = Stable }
let read_only = { full_access with constness = Const }
let unqualified = { access = full_access; aliasing = May_alias }

let both_access a b =
  let constness =
    match (a.constness, b.constness) with
    | Const, _ | _, Const -> Const
    | Mutable, Mutable -> Mutable
  in
  let volatility =
    match (a.volatility, b.volatility) with
    | Volatile, _ | _, Volatile -> Volatile
    | Stable, Stable -> Stable
  in
  { constness; volatility }

let both a b =
  let aliasing =
    match (a.aliasing, b.aliasing) with
    | Restrict, _ | _, Restrict -> Restrict
    | May_alias, May_alias -> May_alias
  in
  { access = both_access a.access b.access; aliasing }

let qualifiers_text { access = { constness; volatility }; aliasing } =
  let const = match constness with Const -> [ "const" ] | Mutable -> [] in
  let volatile =
    match volatility with Volatile -> [ "volatile" ] | Stable -> []
  in
  let restrict =
    match aliasing with Restrict -> [ "restrict" ] | May_alias -> []
  in
  match const @ volatile @ restrict with
  | [] -> None
  | names -> Some (String.concat " " names)
