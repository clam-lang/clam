open Interface_intf.Types

let substitute (substitution : Ty.substitution) value =
  let kind =
    match value.kind with
    | Function signature ->
        Function (Ty.substitute_signature substitution signature)
    | Variable slot -> Variable (Ty.substitute substitution slot)
    | Expression { slot; gives } ->
        Expression { slot = Ty.substitute substitution slot; gives }
    | Constant (Enumerator { enum; value }) ->
        let enum = { enum with id = substitution.body enum.id } in
        Constant (Enumerator { enum; value })
    | Constant (Integer_constant _ | Floating_constant _ | C_string _ | Null) as
      constant ->
        constant
  in
  { value with kind }

let ty { kind; _ } : Ty.t option =
  match kind with
  | Function signature -> Some (Function signature)
  | Variable { ty; _ } | Expression { slot = { ty; _ }; _ } -> Some ty
  | Constant _ -> None

let static_state { linkage; _ } =
  match linkage with
  | C_header { static_state; _ } -> static_state
  | Native | C_symbol -> None
