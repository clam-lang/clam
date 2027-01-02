open Interface_intf.Types

let substitute_enum (substitution : Ty.substitution) (enum : Ty.enum) =
  { enum with id = substitution.body enum.id }

let substitute (substitution : Ty.substitution) value =
  let kind =
    match value.kind with
    | Function ({ signature; _ } as function_) ->
        Function
          {
            function_ with
            signature = Ty.substitute_signature substitution signature;
          }
    | Variable slot -> Variable (Ty.substitute substitution slot)
    | Expression { slot; gives } ->
        Expression { slot = Ty.substitute substitution slot; gives }
    | Constant (Enumerator { enum; value }) ->
        Constant
          (Enumerator { enum = substitute_enum substitution enum; value })
    | Constant (Enum_constant { enum; value }) ->
        Constant
          (Enum_constant { enum = substitute_enum substitution enum; value })
    | Constant
        ( Integer_constant _ | Floating_constant _ | Bool_constant _
        | C_string _ | Null ) as constant ->
        constant
  in
  { value with kind }

let c_string element : Ty.t =
  Ty.mutable_ (Integer element) |> Ty.inside Ty.read_only |> Ty.pointer_to

let constant_type : constant -> Ty.t = function
  | Integer_constant { ty; _ } -> Integer ty
  | Floating_constant { ty; _ } -> Floating ty
  | Bool_constant _ -> Bool
  | Enumerator { enum; _ } | Enum_constant { enum; _ } -> Enum enum
  | C_string { element; _ } -> c_string element
  | Null -> Nullptr

let ty { kind; _ } : Ty.t option =
  match kind with
  | Function { signature; _ } -> Some (Function signature)
  | Variable { ty; _ } | Expression { slot = { ty; _ }; _ } -> Some ty
  | Constant _ -> None

let static { linkage; _ } =
  match linkage with
  | C_header { static; _ } -> static
  | Native | C_symbol -> None

let only_called { linkage; _ } =
  match linkage with
  | C_header { only_called; _ } -> only_called
  | Native | C_symbol -> None

let in_constant { kind; _ } : name_in_constant =
  match kind with
  | Constant (Floating_constant { origin = C_macro Not_in_constant; _ }) ->
      Not_constant
  | Constant constant -> Has_value constant
  | Function function_ -> Function_name function_
  | Variable _ | Expression _ -> Not_constant

let enumerator_being_read value : name_in_constant =
  match value () with
  | Some ({ ty; value } : Integer.typed_value) ->
      Has_value (Integer_constant { ty; value })
  | None -> Reported
