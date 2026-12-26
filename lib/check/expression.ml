open Ast
open State

(* Operators *)

type binary =
  | Arithmetic of Operator.arith
  | Comparison of Operator.compare
  | Logical_and
  | Logical_or
  | Default

let classify : binary_op -> binary = function
  | Mul -> Arithmetic Mul
  | Div -> Arithmetic Div
  | Rem -> Arithmetic Rem
  | Add -> Arithmetic Add
  | Sub -> Arithmetic Sub
  | Shl -> Arithmetic Shl
  | Shr -> Arithmetic Shr
  | Bit_and -> Arithmetic Bit_and
  | Bit_xor -> Arithmetic Bit_xor
  | Bit_or -> Arithmetic Bit_or
  | Lt -> Comparison Lt
  | Gt -> Comparison Gt
  | Le -> Comparison Le
  | Ge -> Comparison Ge
  | Eq -> Comparison Eq
  | Ne -> Comparison Ne
  | And -> Logical_and
  | Or -> Logical_or
  | Default_to -> Default

let arithmetic_operator op =
  match classify op with
  | Arithmetic op -> Some op
  | Comparison _ | Logical_and | Logical_or | Default -> None

(* Literals *)

type literal =
  | Number of Literal.t
  | Boolean of bool
  | Null_pointer
  | Strings of string_literal list  (** next to each other, to be joined *)
  | Unsupported

and string_literal = { prefix : Token.string_prefix; text : string }

let string_literal : Token.t -> string_literal option = function
  | { kind = String { prefix; text }; _ } -> Some { prefix; text }
  | _ -> None

let literal (st : State.t) l =
  let tokens = Expr_lit.tokens l in
  match List.map (fun (t : Token.t) -> t.kind) tokens with
  | [ Int_const text ] -> Number (Literal.integer text)
  | [ Float_const text ] ->
      Number (Literal.floating text ~long_double:st.target.long_double)
  | [ Char_const text ] ->
      Number (Literal.character text ~char:(Plain_char st.target.char))
  | [ True ] -> Boolean true
  | [ False ] -> Boolean false
  | [ Nullptr ] -> Null_pointer
  | String _ :: _ -> Strings (List.filter_map string_literal tokens)
  | _ -> Unsupported

let whole_value st e (whole : Literal.whole) =
  match Literal.integer_type whole with
  | Some ty -> typed (Int whole.value) (Integer ty)
  | None -> reject st e Errors.too_large

let real_value st e ({ digits; ty } : Literal.real) =
  let value = Floating.of_literal ty digits in
  if Floating.is_finite value then typed (Floating value) (Floating ty)
  else reject st e (fun span -> Errors.literal_too_large span (Floating ty))

let number st e : Literal.t -> Typed.expr = function
  | Number (Whole whole) -> whole_value st e whole
  | Number (Real real) -> real_value st e real
  | Malformed -> invalid
  | Wrong error -> reject st e (fun span -> Errors.text span error)
  | Not_implemented what ->
      reject st e (fun span -> Diagnostic.not_implemented span what)

let string_element (st : State.t) : Token.string_prefix -> Integer.t = function
  | Plain | C_string -> Plain_char st.target.char
  | Utf8 -> Ranked (Char, Unsigned)
  | Utf16 -> Ranked (Short, Unsigned)
  | Utf32 -> Ranked (Int, Unsigned)
  | Wide -> st.target.wchar

let text_width element : Text.width =
  match Integer.width element with
  | 8 -> Bits8
  | 16 -> Bits16
  | 32 -> Bits32
  | _ -> failwith "a character of another width"

(* Each literal is decoded alone, so that an escape ends with it. *)
let units_of width strings =
  strings
  |> List.fold ~init:(Ok []) (fun units { text; _ } ->
      Result.bind units (fun units ->
          Text.units width text
          |> Result.map (fun more -> List.rev_append more units)))
  |> Result.map List.rev

let string_of_prefix st e prefix strings =
  let element = string_element st prefix in
  let slot =
    Ty.qualify
      { Ty.unqualified with constness = Const }
      (Ty.mutable_ (Integer element))
  in
  let ty : Ty.t =
    match (prefix : Token.string_prefix) with
    | C_string -> Pointer slot
    | Plain | Utf8 | Utf16 | Utf32 | Wide -> Slice slot
  in
  match units_of (text_width element) strings with
  | Ok units -> typed (Text units) ty
  | Error error -> reject st e (fun span -> Errors.text span error)

let string st e strings =
  match strings with
  | { prefix; _ } :: rest
    when List.for_all
           (fun (other : string_literal) -> other.prefix = prefix)
           rest ->
      string_of_prefix st e prefix strings
  (* The parser has reported prefixes that differ. *)
  | _ -> invalid

(* Names *)

type name =
  | Local_or_global of Ty.slot
  | Function_name of Ty.signature
  | Constant_name of Interface.constant
  | Expression_name of { slot : Ty.slot; gives : Interface.gives }
  | Type_name

(* What a symbol is. [None] when its declaration has been reported. *)
let kind_of (st : State.t) symbol =
  match
    ( Symbols.find_opt symbol st.locals,
      Symbols.find_opt symbol st.constants,
      Symbols.find_opt symbol st.interface.values )
  with
  | Some slot, _, _ | None, None, Some { kind = Variable slot; _ } ->
      Some (Local_or_global slot)
  | None, Some constant, _ | None, None, Some { kind = Constant constant; _ } ->
      Some (Constant_name constant)
  | None, None, Some { kind = Function signature; _ } ->
      Some (Function_name signature)
  | None, None, Some { kind = Expression { slot; gives }; _ } ->
      Some (Expression_name { slot; gives })
  | None, None, None
    when Symbols.mem symbol st.local_types
         || Symbols.mem symbol st.interface.types ->
      Some Type_name
  | None, None, None -> None

let without_parens = Uses.without_parens

let takes ({ params; is_variadic; _ } : Ty.signature) args =
  let compared = List.compare_lengths args params in
  if is_variadic then compared >= 0 else compared = 0

let symbol_of_path (st : State.t) p =
  Expr_path.path p |> Option.and_then (fun path -> Resolve.use path st.resolved)

(* Members *)

(* A C enum's bits have another sign than its type. *)
let range_of ({ slot; bits; _ } : Ty.field) =
  match (bits, slot.ty) with
  | Some { width; laid_out_as = Integer laid_out_as }, Integer ty
    when width > 0 && width < Integer.width ty ->
      Some (Integer.range laid_out_as ~bits:width)
  | _ -> None

let field_member index ({ name; bits; is_unaligned; _ } as field : Ty.field) =
  let is_bit_field = Option.is_some bits in
  { Typed.index; name; is_bit_field; range = range_of field; is_unaligned }

(* A value that a member is given. *)
let fitted (member : Typed.member) (value : Typed.expr) ~at =
  match (member.range, value.ty) with
  | Some range, Integer _ -> typed (In_range { value; range; at }) value.ty
  | _ -> value

let stored (place : Typed.place) value ~at =
  match place with
  | Member (_, member) -> fitted member value ~at
  | Variable _ | Deref _ | Element _ -> value

type found = {
  through : (Typed.member * Ty.slot) list;
  member : Typed.member;
  slot : Ty.slot;
}

let rec find_member st id name =
  Ty.fields (structs st) id
  |> List.find_mapi (fun index ({ slot; _ } as field : Ty.field) ->
      match (field.name, slot.ty) with
      | Some other, _ when String.equal other name ->
          Some { through = []; member = field_member index field; slot }
      | None, (Struct inner | Union inner) ->
          find_member st inner name
          |> Option.map (fun found ->
              let through = (field_member index field, slot) in
              { found with through = through :: found.through })
      | (Some _ | None), _ -> None)

(* Expressions *)

let is_conditional e =
  match without_parens e with Expr_cond _ -> true | _ -> false

(* Whether an expression is a braced initializer, or a `?:` that can give one, so
   that it needs a type from what is around it. *)
let rec can_be_braced e =
  match without_parens e with
  | Expr_braced _ -> true
  | Expr_cond c ->
      [ Expr_cond.then_ c; Expr_cond.else_ c ]
      |> List.exists (Option.fold ~none:false ~some:can_be_braced)
  | _ -> false

let is_pointer : Ty.t -> bool = function
  | (Pointer _ | Optional _) as ty -> not (Ty.points_to_function ty)
  | Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ | Error
    ->
      false

let pointer_arithmetic st e =
  reject st e (fun span ->
      Diagnostic.not_implemented span "pointer arithmetic is")

(* Whether a pointer to a [ty] there may be one that its type must not be. *)
let is_unaligned place (ty : Ty.t) =
  let rec inside : Typed.place -> bool = function
    | Variable _ | Deref _ | Element { base = In_slice _ | At_pointer _; _ } ->
        false
    | Member (place, { is_unaligned; _ }) -> is_unaligned || inside place
    | Element { base = In_array { place; _ }; _ } -> inside place
  in
  (not (Ty.has_any_alignment ty)) && inside place

(* A slice points to the elements, so they must be somewhere. *)
let whole_array st e (array : Typed.expr) ~length ~into =
  match (array.desc, Cst.Node.span (expr_syntax e)) with
  | Load { place; _ }, _ when is_unaligned place array.ty ->
      reject st e Errors.address_of_unaligned
  | Load { place; _ }, Some at ->
      let base = Typed.In_array { place; length } in
      typed (Part { base; low = None; high = None; at }) into
  | _ -> reject st e Errors.slice_of_value

(* What a value converts from. A slice of an array points to where the array was
   read from, so it needs the qualifiers of that. Any other value is a copy. *)
let source (value : Typed.expr) : Ty.slot =
  match (value.desc, value.ty) with
  | Load { qualifiers; _ }, Array _ ->
      Ty.qualify qualifiers (Ty.mutable_ value.ty)
  | _ -> Ty.mutable_ value.ty

let coerce st e (value : Typed.expr) ~into =
  match (value.ty, into) with
  | Array { length; _ }, Ty.Slice _ -> whole_array st e value ~length ~into
  | _ -> typed (Coerce value) into

(* Arithmetic *)

(* The value of what is done to a literal, which is then one itself. *)
let folded (operand : Typed.expr) (e : Typed.expr) =
  match operand.desc with
  | Int _ | Floating _ | Bool _ -> (
      match Constant.eval e with
      | Ok (Int_value { value; _ }) -> typed (Int value) e.ty
      | Ok (Floating_value { value; _ }) -> typed (Floating value) e.ty
      | Ok (Bool_value b) -> typed (Bool b) e.ty
      | Ok _ | Error _ -> e)
  | _ -> e

(* The `bool` that a number was made from, which is as true as the number. *)
let truth_in (value : Typed.expr) =
  match value.desc with
  | Convert { value = { ty = Bool; _ } as truth; _ } -> truth
  | _ -> value

let converted (value : Typed.expr) (into : Ty.t) ~at =
  match (into, truth_in value) with
  | _ when Ty.agrees value.ty into -> value
  | Bool, ({ ty = Bool; _ } as truth) -> truth
  | _ -> folded value (typed (Convert { value; at }) into)

(* [None] for an expression with no tokens, which the parser has reported. *)
let converted_at e value into =
  Cst.Node.span (expr_syntax e)
  |> Option.fold ~none:invalid ~some:(fun at -> converted value into ~at)

let int_of_truth e (truth : Typed.expr) =
  match truth.ty with
  | Bool -> converted_at e truth (Integer Integer.int)
  | _ -> truth

let member_read (value : Typed.expr) =
  match value.desc with
  | Load { place = Member (_, member); _ } | Member_of { member; _ } ->
      Some member
  | _ -> None

(* As C compilers have it, a bit-field is promoted by its width, whatever its
   type. *)
let promoted_type (value : Typed.expr) : Ty.t =
  let has ty ({ from; to_ } : Integer.range) =
    Integer.fits ty from && Integer.fits ty to_
  in
  let unsigned = Integer.unsigned Integer.int in
  match member_read value with
  | Some { range = Some range; _ } when has Integer.int range ->
      Integer Integer.int
  | Some { range = Some range; _ } when has unsigned range -> Integer unsigned
  | Some _ | None -> Ty.promoted value.ty

let promote value ~at = converted value (promoted_type value) ~at

(* What an operator takes. *)
type operands = Numbers | Integers of { operator : string }

let operands_of op =
  match Floating.operator op with
  | Some _ -> Numbers
  | None -> Integers { operator = Operator.arith_text op }

let arithmetic st e ~on desc (ty : Ty.t) =
  match ty with
  | Integer _ | Bool -> typed desc ty
  | Floating _ -> (
      match on with
      | Numbers -> typed desc ty
      | Integers { operator } ->
          reject st e (fun span -> Errors.not_for_floating span ~operator ty))
  | Void -> reject st e Errors.not_a_value
  | (Pointer _ | Optional _) as ty when Ty.points_to_function ty ->
      reject st e (fun span -> Errors.no_arithmetic span ty)
  | Pointer _ | Optional _ -> pointer_arithmetic st e
  | Nullptr | Function _ | Enum _ | Struct _ | Union _ | Enum_union _
  | Abstract _ | Array _ | Slice _ ->
      reject st e (fun span -> Errors.no_arithmetic span ty)
  | Error -> invalid

let usual_conversions lhs rhs ~at =
  let ty = Ty.common (promoted_type lhs) (promoted_type rhs) in
  (converted lhs ty ~at, converted rhs ty ~at, ty)

type side = { written : expr; value : Typed.expr }
type operation = { lhs : Typed.expr; rhs : Typed.expr; computed_in : Ty.t }

let operation st (op : Operator.arith) lhs rhs ~at =
  let is_number { written; value } =
    let checked =
      arithmetic st written ~on:(operands_of op) value.desc value.ty
    in
    Ty.is_arithmetic checked.ty
  in
  let is_wrong { value; _ } = value.ty = Error in
  if is_wrong lhs || is_wrong rhs then None
  else if not (is_number lhs && is_number rhs) then None
  else
    match op with
    | Shl | Shr ->
        let lhs = promote lhs.value ~at and rhs = promote rhs.value ~at in
        Some { lhs; rhs; computed_in = lhs.ty }
    | Mul | Div | Rem | Add | Sub | Bit_and | Bit_xor | Bit_or ->
        let lhs, rhs, computed_in = usual_conversions lhs.value rhs.value ~at in
        Some { lhs; rhs; computed_in }

let report_written st written diagnostic =
  written
  |> Option.and_then (fun e -> Cst.Node.span (expr_syntax e))
  |> Option.iter (fun span -> report st (diagnostic span))

(* A number that converts without a cast. *)
let converted_implicitly st e (found : Typed.expr) into =
  match
    Constant.eval found |> Result.to_option
    |> Option.and_then (Constant.converted_badly ~into)
  with
  | Some becomes ->
      reject st e (fun span -> Errors.constant_does_not_fit span ~becomes into)
  | None -> converted_at e found into

let require st e ~expected (found : Typed.expr) =
  if Ty.agrees expected found.ty then found
  else if Ty.is_arithmetic expected && Ty.is_arithmetic found.ty then
    converted_implicitly st e found expected
  else if Ty.coerces ~from:(source found) ~into:expected then
    coerce st e found ~into:expected
  else
    reject st e (fun span ->
        Errors.mismatch span ~expected ~found:(source found))

(* What is known after a condition that holds, and after one that does not. *)
type outcomes = { holds : Flow.facts; fails : Flow.facts }

(* The variable an optional is loaded from, if something can be known of it
   until it is assigned to. *)
let rec narrowable (st : State.t) (e : Typed.expr) =
  match (e.desc, e.ty) with
  | Coerce e, _ -> narrowable st e
  | ( Load { place = Variable symbol; qualifiers = { volatility = Stable; _ } },
      Optional _ )
    when Symbols.mem symbol st.locals
         && not (Symbol.Set.mem symbol st.addressed) ->
      Some symbol
  | _ -> None

let rec is_null (e : Typed.expr) =
  match e.desc with Null -> true | Coerce e -> is_null e | _ -> false

let compared_to_null st a b =
  if is_null b then narrowable st a
  else if is_null a then narrowable st b
  else None

(* A condition with no conditions in it. *)
let simple_outcomes (st : State.t) (condition : Typed.expr) =
  let here = Flow.here st.flow in
  let finds_present symbol = Flow.with_present symbol here in
  let found = Option.fold ~none:here ~some:finds_present in
  match condition.desc with
  | Compare (Ne, a, b) ->
      { holds = found (compared_to_null st a b); fails = here }
  | Compare (Eq, a, b) ->
      { holds = here; fails = found (compared_to_null st a b) }
  | _ -> { holds = found (narrowable st condition); fails = here }

(* What an expression is before it is used. *)
type located =
  | Function_at of Typed.expr  (** a function, by a pointer to it *)
  | In_place of Typed.place * Ty.slot
  | Value of Typed.expr  (** in no place of its own, as what a call returns *)

type sequence =
  | Sequence of Typed.sequence * Ty.slot  (** and what each element is *)
  | Array_alone of Typed.expr * Ty.t  (** in no place of its own *)

(* The type of a length: `size_t`. *)
let size = Ty.Integer (Ranked (Long, Unsigned))

(* What a braced initializer can give a value: a member, or one in an anonymous
   member, which the path goes through. *)
type position = { path : Typed.member list; slot : Ty.slot }

(* The members that a value with no designator can be for, the next one first. *)
type rest = Known of position list | Unknown

let pointee (pointer : Typed.expr) =
  match pointer.ty with
  | Pointer { ty; _ } -> ty
  | _ -> failwith "a function that nothing points to"

let located_ty = function
  | In_place (_, { ty; _ }) | Value { ty; _ } -> ty
  | Function_at pointer -> pointee pointer

(* Whether [x.f(a)] can only be a method call, for the type of [x]: one with a
   module of its own that has no member of that name. *)
let rec is_method st (token : Token.t) (ty : Ty.t) =
  match (ty, Token.name token) with
  | Pointer { ty; _ }, _ -> is_method st token ty
  | (Struct id | Union id), Some name ->
      Option.is_none (incomplete st ty)
      && Option.is_none (find_member st id name)
  | Slice _, Some ("len" | "ptr") -> false
  | Slice _, Some _ -> true
  | Abstract _, _ -> true
  | ( ( Integer _ | Floating _ | Bool | Void | Optional _ | Nullptr | Struct _
      | Union _ | Enum_union _ | Function _ | Enum _ | Array _ | Slice _ | Error
        ),
      _ ) ->
      false

let without_zero st id = Ty.field_without_zero (structs st) (enums st) id

(* Braced initializers of structs and unions *)

let positions st (ty : Ty.t) =
  match ty with
  | Struct id | Union id ->
      Ty.fields (structs st) id
      |> List.mapi (fun index field -> (index, field))
      |> List.filter (fun (_, field) -> not (Ty.is_padding field))
      |> List.map (fun (index, (field : Ty.field)) ->
          { path = [ field_member index field ]; slot = field.slot })
  | _ -> failwith "the members of another type"

let same (a : Typed.member) (b : Typed.member) = a.index = b.index

let member_type st ty member =
  positions st ty
  |> List.find_map (fun { path; slot } ->
      if List.for_all (same member) path then Some slot.ty else None)
  |> Option.get

(* As in C, first those left in the anonymous member that the path is in. *)
let rec positions_after st (ty : Ty.t) = function
  | [] -> []
  | (member : Typed.member) :: inner ->
      let within =
        match inner with
        | [] -> []
        | _ :: _ -> positions_after st (member_type st ty member) inner
      in
      let after =
        match ty with
        | Union _ -> []
        | _ ->
            positions st ty
            |> List.filter (fun { path; _ } ->
                List.for_all
                  (fun (other : Typed.member) -> other.index > member.index)
                  path)
      in
      List.map (fun at -> { at with path = member :: at.path }) within @ after

(* Most often the member is the next one, and the list need not be made again. *)
let left_after st (ty : Ty.t) path ~rest =
  match (ty, rest) with
  | Struct _, Known (next :: after) when List.equal same next.path path -> after
  | _ -> positions_after st ty path

type clash = Distinct | Same_member | Same_union of Ty.t

let rec clash_of st (ty : Ty.t) a b =
  match (a, b) with
  | [], _ | _, [] -> Same_member
  | a :: inside_a, b :: inside_b when same a b ->
      clash_of st (member_type st ty a) inside_a inside_b
  | _ :: _, _ :: _ -> (
      match ty with Union _ -> Same_union ty | _ -> Distinct)

let clash st ty path given =
  given
  |> List.find_map (fun (other, _) ->
      match clash_of st ty path other with
      | Distinct -> None
      | (Same_member | Same_union _) as clash -> Some clash)
  |> Option.value ~default:Distinct

(* What the paths that go through a member have after it. *)
let inside member given =
  given
  |> List.filter_map (fun (path, value) ->
      match path with
      | first :: rest when same first member -> Some (rest, value)
      | _ -> None)

let rec missing_in st (ty : Ty.t) given : Errors.missing list =
  let of_member ((member : Typed.member), member_ty) =
    match (inside member given, member.name) with
    | ([], _) :: _, _ -> []
    | _, Some name -> [ Errors.Member name ]
    | given, None -> missing_in st member_ty given
  in
  let all =
    positions st ty
    |> List.concat_map (fun { path; slot } ->
        List.map (fun member -> (member, slot.ty)) path)
  in
  match (ty, given) with
  | Union _, [] -> (
      match List.concat_map of_member all with
      | [] -> []
      | names -> [ One_of names ])
  | Union _, (member :: _, _) :: _ ->
      of_member (member, member_type st ty member)
  | _ -> List.concat_map of_member all

let rec layout st (ty : Ty.t) given : Typed.layout =
  match (ty, given) with
  | _, ([], index) :: _ -> Value_at index
  | Union id, (member :: _, _) :: _ ->
      Union_of
        (id, member, layout st (member_type st ty member) (inside member given))
  (* A union with nothing given has no members. *)
  | (Struct id | Union id), _ ->
      Struct_of
        ( id,
          positions st ty
          |> List.concat_map (fun { path; slot } ->
              List.map
                (fun member -> layout st slot.ty (inside member given))
                path) )
  | _ -> failwith "the members of another type"

let not_implemented_at st node what =
  span node
  |> Option.iter (fun span -> report st (Diagnostic.not_implemented span what));
  None

(* `(T)` where `T` names a type. The parser cannot tell it from a value. *)
let type_in_parens st e =
  match e with
  | Expr_paren parens -> (
      match
        Uses.named st.resolved e
        |> Option.and_then (fun symbol -> kind_of st symbol)
      with
      | Some Type_name ->
          Expr_paren.as_type parens |> Option.map (fun ty -> (parens, ty))
      | Some
          ( Local_or_global _ | Function_name _ | Constant_name _
          | Expression_name _ )
      | None ->
          None)
  | _ -> None

let postfix_base = function
  | Expr_call c -> Expr_call.callee c
  | Expr_index i -> Expr_index.base i
  | Expr_field f -> Expr_field.base f
  | Expr_slice s -> Expr_slice.base s
  | Expr_postfix p -> Expr_postfix.operand p
  | Expr_lit _ | Expr_path _ | Expr_paren _ | Expr_prefix _ | Expr_binary _
  | Expr_cond _ | Expr_sizeof _ | Expr_alignof _ | Expr_compound _ | Expr_cast _
  | Expr_macro _ | Expr_braced _ | Expr_error _ ->
      None

let is_cast_call st = function
  | Expr_call c ->
      Expr_call.callee c
      |> Option.and_then (type_in_parens st)
      |> Option.is_some
  | _ -> false

(* What C reads as a cast in another way than the tree has it, and why that is
   rejected: `(T)-x` is a subtraction here, and `(T)(x).y` a member of
   `(T)(x)`. *)
let misread_cast st e =
  match (type_in_parens st e, postfix_base e) with
  | Some _, _ -> Some (e, Errors.type_in_parens)
  | None, Some base when is_cast_call st base ->
      Some (base, Errors.cast_before_postfix)
  | None, _ -> None

(* An expression where a type is required. *)
let rec expr st ~(expected : Ty.t) e =
  match e with
  | Expr_braced b -> braced st b ~expected
  | Expr_paren _ when is_conditional e -> expr st ~expected (without_parens e)
  (* The branches of one that is a number convert to one type first. *)
  | Expr_cond c when not (Ty.is_arithmetic expected) ->
      let condition, then_, else_ =
        each_branch st c ~check:(sub st ~expected)
      in
      typed (Conditional { condition; then_; else_ }) expected
  | _ -> require st e ~expected (infer_present st e)

and sub st ~expected e = Option.fold ~none:invalid ~some:(expr st ~expected) e

(* An expression with nothing around it that requires a type. *)
and infer_present st e =
  match misread_cast st e with
  | Some (at, diagnostic) -> reject st at diagnostic
  | None -> infer_as_read st e

and infer_as_read st e =
  match e with
  | Expr_lit l -> typed_literal st e l
  | Expr_path _ | Expr_field _ | Expr_index _ -> load (locate st e)
  | Expr_paren p -> infer st (Expr_paren.inner p)
  | Expr_prefix p -> prefix st e p
  | Expr_postfix p -> postfix st e p
  | Expr_binary b -> binary st e b
  | Expr_cond c -> conditional st e c
  | Expr_call c -> call st c
  | Expr_compound c -> compound st c
  | Expr_cast c ->
      let into =
        Expr_cast.ty c |> Option.fold ~none:Ty.Error ~some:(converted_to st)
      in
      infer st (Expr_cast.operand c) |> cast st e into ~at:(operator_span c)
  | Expr_macro m -> macro st e m
  | Expr_braced _ -> reject st e Errors.braced_unknown
  | Expr_slice s -> part st s
  (* [Resolve] has reported these. *)
  | Expr_sizeof _ | Expr_alignof _ | Expr_error _ -> invalid

and infer st e = Option.fold ~none:invalid ~some:(infer_present st) e

and typed_literal st e l =
  match literal st l with
  | Boolean b -> typed (Bool b) Bool
  | Number value -> number st e value
  | Null_pointer -> typed Null Nullptr
  | Strings strings -> string st e strings
  | Unsupported ->
      reject st e (fun span ->
          Diagnostic.not_implemented span "this kind of literal is")

(* Places *)

and load = function
  | In_place (place, { ty; qualifiers }) ->
      typed (Load { place; qualifiers }) ty
  (* As in C, a function that is used as a value is a pointer to it. *)
  | Function_at value | Value value -> value

and locate st e =
  match misread_cast st e with
  | Some (at, diagnostic) -> Value (reject st at diagnostic)
  | None -> locate_as_read st e

and locate_as_read st e =
  match e with
  | Expr_path p -> locate_path st e p
  | Expr_paren p ->
      Expr_paren.inner p |> Option.fold ~none:(Value invalid) ~some:(locate st)
  | Expr_prefix p when Expr_prefix.op p = Some Dereference ->
      let pointer = infer st (Expr_prefix.operand p) in
      dereference st e pointer
  | Expr_field f -> locate_member st f
  | Expr_index i -> locate_element st i
  | _ -> Value (infer_present st e)

and locate_path st e p =
  match
    symbol_of_path st p
    |> Option.and_then (fun symbol ->
        kind_of st symbol |> Option.map (fun kind -> (symbol, kind)))
  with
  | None -> Value invalid
  | Some (symbol, Local_or_global { ty; _ }) when Flow.is_unset st.flow symbol
    ->
      Flow.assign st.flow symbol;
      Value
        (reject st e (fun span -> Errors.unset span (Symbol.name symbol) ty))
  | Some (symbol, Local_or_global { ty = Optional ty; qualifiers })
    when Flow.is_present st.flow symbol ->
      In_place (Variable symbol, Ty.qualify qualifiers (Ty.mutable_ ty))
  | Some (symbol, Local_or_global slot) -> In_place (Variable symbol, slot)
  | Some (symbol, Function_name signature) ->
      let ty = Ty.mutable_ (Function signature) in
      Function_at (typed (Function symbol) (Pointer ty))
  | Some (_, Constant_name (Integer_constant { ty; value })) ->
      Value (typed (Int value) (Integer ty))
  | Some (_, Constant_name (Floating_constant { ty; value })) ->
      Value (typed (Floating value) (Floating ty))
  | Some (_, Constant_name (Enumerator { enum; value })) ->
      Value (typed (Int value) (Enum enum))
  | Some (_, Constant_name (C_string { element; units })) ->
      Value (typed (Text units) (Interface.c_string element))
  | Some (_, Constant_name Null) -> Value (typed Null Nullptr)
  | Some (symbol, Expression_name { slot; gives }) ->
      evaluated symbol slot gives
  | Some (_, Type_name) -> Value (reject st e Errors.type_as_value)

and evaluated symbol slot gives =
  let signature = Interface.evaluating slot gives in
  let callee =
    typed (Function symbol) (Pointer (Ty.mutable_ (Function signature)))
  in
  let result = typed (Call { callee; args = [] }) signature.result in
  match gives with
  | Place -> In_place (Deref result, slot)
  | Value -> Value result

and dereference st e (pointer : Typed.expr) =
  let rejected diagnostic = Value (reject st e diagnostic) in
  match pointer.ty with
  | Pointer { ty = Void; _ } -> rejected Errors.void_pointer
  | Pointer { ty = Function _; _ } -> Function_at pointer
  | Pointer slot -> (
      match incomplete st slot.ty with
      | Some diagnostic -> rejected diagnostic
      | None -> In_place (Deref pointer, slot))
  | Optional _ as ty -> rejected (fun span -> Errors.optional_pointer span ty)
  | ( Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
    | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ ) as ty
    ->
      rejected (fun span -> Errors.not_a_pointer span ty)
  | Error -> Value invalid

(* `.` looks through any number of pointers. *)
and through_pointers st e located =
  match located with
  | In_place (_, { ty = Pointer _; _ }) | Value { ty = Pointer _; _ } ->
      through_pointers st e (dereference st e (load located))
  | In_place _ | Function_at _ | Value _ -> located

and locate_member st f =
  match (Expr_field.base f, Expr_field.name f) with
  | Some base, Some token -> locate st base |> member_at st base token
  | _ -> Value invalid

and member_at st base token located =
  let located = through_pointers st base located in
  match located_ty located with
  | Slice element -> Value (slice_member st token (load located) element)
  | ty -> member_of st base token located ty

and member_of st base token located ty =
  match (member st base token ty, located) with
  | None, _ -> Value invalid
  | Some _, Function_at _ -> failwith "a member of a function"
  | Some { through; member; slot }, (In_place _ | Value _) ->
      List.fold ~init:located step_into (through @ [ (member, slot) ])

(* As in C, a member of what is `const` or `volatile` is so too. *)
and step_into located (member, (slot : Ty.slot)) =
  match located with
  | In_place (place, { qualifiers; _ }) ->
      In_place (Member (place, member), Ty.qualify qualifiers slot)
  | Value value -> Value (typed (Member_of { value; member }) slot.ty)
  | Function_at _ -> failwith "a member of a function"

and slice_member st (token : Token.t) slice element =
  match Token.name token with
  | Some "len" -> typed (Length_of slice) size
  | Some "ptr" -> typed (Pointer_of slice) (Pointer element)
  | Some name ->
      report st (Errors.no_slice_member token.span name);
      invalid
  | None -> invalid

and locate_element st i =
  match Expr_index.base i with
  | None -> Value invalid
  | Some written -> (
      let base = sequence st written ~otherwise:Errors.not_indexable in
      let index = index st (Expr_index.index i) in
      let at = operator_span i in
      match base with
      | Some (Sequence (base, element)) ->
          In_place (Element { base; index; at }, element)
      | Some (Array_alone (array, element)) ->
          Value (typed (Element_of { array; index; at }) element)
      | None -> Value invalid)

(* What is indexed or sliced. *)
and sequence st e ~otherwise =
  let rejected diagnostic =
    ignore (reject st e diagnostic);
    None
  in
  let located = locate st e in
  let ty = located_ty located in
  match (ty, located) with
  | Array { element; length }, In_place (place, { qualifiers; _ }) ->
      let element = Ty.qualify qualifiers (Ty.mutable_ element) in
      Some (Sequence (In_array { place; length }, element))
  | Array { element; _ }, Value array -> Some (Array_alone (array, element))
  | Array _, Function_at _ -> failwith "a function that is an array"
  | Slice element, _ -> Some (Sequence (In_slice (load located), element))
  | Pointer { ty = Void; _ }, _ -> rejected Errors.void_pointer
  | Pointer { ty = Function _; _ }, _ ->
      rejected (fun span -> Errors.no_elements_of_function span ty)
  | Pointer element, _ -> (
      match incomplete st element.ty with
      | Some diagnostic -> rejected diagnostic
      | None -> Some (Sequence (At_pointer (load located), element)))
  | Optional _, _ -> rejected (fun span -> Errors.optional_pointer span ty)
  | ( ( Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
      | Struct _ | Union _ | Enum_union _ | Abstract _ ),
      _ ) ->
      rejected (fun span -> otherwise span ty)
  | Error, _ -> None

(* As in C, an index can have any integer type. *)
and index st e =
  let value : Typed.expr = infer st e in
  match (value.ty, e) with
  | (Integer _ | Error), _ | _, None -> value
  | Bool, Some e -> converted_at e value (Integer Integer.int)
  | ty, Some e -> reject st e (fun span -> Errors.not_an_integer span ty)

and part st s =
  match Expr_slice.base s with
  | None -> invalid
  | Some written -> (
      let base = sequence st written ~otherwise:Errors.not_sliceable in
      let bound = Option.map (fun e -> index st (Some e)) in
      let low = bound (Expr_slice.low s) in
      let high = bound (Expr_slice.high s) in
      match base with
      | Some (Sequence (At_pointer { ty; _ }, _)) ->
          reject st written (fun span -> Errors.not_sliceable span ty)
      | Some (Sequence (In_array { place; _ }, element))
        when is_unaligned place element.ty ->
          reject st written Errors.address_of_unaligned
      | Some (Sequence (base, element)) ->
          typed (Part { base; low; high; at = operator_span s }) (Slice element)
      | Some (Array_alone _) -> reject st written Errors.slice_of_value
      | None -> invalid)

(* The member that a token names in a value of type [ty], which [base] has. *)
and member st base (token : Token.t) (ty : Ty.t) =
  let rejected diagnostic =
    ignore (reject st base diagnostic);
    None
  in
  match (ty, Token.name token) with
  | (Struct id | Union id), Some name -> (
      match incomplete st ty with
      | Some diagnostic -> rejected diagnostic
      | None ->
          let found = find_member st id name in
          if Option.is_none found then
            report st (Errors.no_member token.span ~name ty);
          found)
  | Optional _, _ -> rejected (fun span -> Errors.optional_pointer span ty)
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Nullptr | Function _
      | Enum _ | Enum_union _ | Abstract _ | Array _ | Slice _ ),
      _ ) ->
      rejected (fun span -> Errors.no_members span ty)
  | Error, _ | _, None -> None

(* The place of an expression, which must have one: [otherwise] says so. *)
and place st e ~otherwise = place_of st e (locate st e) ~otherwise

and place_of st e located ~otherwise =
  match (located, without_parens e) with
  | In_place (place, slot), _ -> Some (place, slot)
  | Value { ty = Error; _ }, _ -> None
  | Value { desc = Length_of _ | Pointer_of _; _ }, _ ->
      ignore (reject st e Errors.part_of_slice);
      None
  | Value _, Expr_compound _ ->
      ignore
        (reject st e (fun span ->
             Diagnostic.not_implemented span
               "changing or pointing to a compound literal is"));
      None
  | (Function_at _ | Value _), _ ->
      ignore (reject st e otherwise);
      None

(* A variable alone is not read, so it need not have a value yet, and has its
   type as declared. *)
and target st e =
  let named =
    Uses.named st.resolved e
    |> Option.and_then (fun symbol ->
        kind_of st symbol |> Option.map (fun kind -> (symbol, kind)))
  in
  let found =
    match named with
    | Some (symbol, Local_or_global slot) -> Some (Typed.Variable symbol, slot)
    | Some (_, Function_name _) ->
        ignore (reject st e Errors.not_a_variable);
        None
    | Some (_, (Type_name | Constant_name _ | Expression_name _)) | None ->
        place st e ~otherwise:Errors.not_a_variable
  in
  match found with
  | Some (_, slot) when not (Ty.is_assignable (structs st) slot) ->
      ignore (reject st e (fun span -> Errors.assigned_const span slot));
      None
  | Some (place, { ty; qualifiers }) -> Some ({ Typed.place; qualifiers }, ty)
  | None -> None

and address_of st operand =
  match operand with
  | None -> invalid
  | Some e -> (
      match locate st e with
      | Function_at pointer -> pointer
      | located -> (
          match place_of st e located ~otherwise:Errors.no_address with
          | Some (Member (_, { is_bit_field = true; _ }), _) ->
              reject st e Errors.address_of_bits
          | Some (place, { ty; _ }) when is_unaligned place ty ->
              reject st e Errors.address_of_unaligned
          | Some (place, slot) -> typed (Address_of place) (Pointer slot)
          | None -> invalid))

(* Braced initializers *)

and compound st c =
  let ty = written_type st (Expr_compound.ty c) in
  Expr_compound.initializer_ c
  |> Option.fold ~none:invalid ~some:(braced st ~expected:ty)

and written_type st : operand option -> Ty.t = function
  | Some (Operand_type written) -> value_type st written
  | Some (Operand_either operand) -> value_type_either st operand
  | Some (Operand_expr e) -> (reject st e Interface.not_a_type).ty
  | None -> Error

(* Conversions *)

(* A value is cast to `void` to be dropped. *)
and converted_to st : operand -> Ty.t = function
  | Operand_type written -> result_type st written
  | (Operand_either _ | Operand_expr _) as operand ->
      written_type st (Some operand)

and macro st e m =
  match (Macro.conversion m, Expr_macro.arguments m) with
  (* [Resolve] has reported it. *)
  | None, _ -> invalid
  | Some conversion, Arguments [ ty; value ] -> (
      let ty = converted_to st ty in
      match value with
      | Operand_expr value -> convert st e m conversion ty value
      | Operand_either value ->
          Type_or_expr.as_expr value
          |> Option.fold ~none:invalid ~some:(convert st e m conversion ty)
      | Operand_type _ -> reject st e Errors.type_as_value)
  | Some conversion, (No_arguments | String_argument _ | Arguments _) ->
      reject st e (fun span ->
          Errors.conversion_arguments span (Macro.text conversion))

and convert st e m (conversion : Macro.conversion) (into : Ty.t) operand =
  let value = infer_present st operand in
  match conversion with To_enum -> to_enum st e into value ~at:(macro_span m)

(* Of a constant, what the check finds is known already. *)
and to_enum st e into (value : Typed.expr) ~at =
  match (value.ty, into) with
  | Error, _ | _, Error -> invalid
  | Integer _, Enum enum -> (
      let enumerators = enumerators st enum in
      let converted = typed (To_enum { value; enumerators; at }) into in
      match Constant.eval converted with
      | Error (Undefined No_enumerator) ->
          reject st e (fun span -> Errors.no_such_enumerator span into)
      | Ok _ | Error _ -> converted)
  | from, Enum _ -> reject st e (fun span -> Errors.not_from_integer span ~from)
  | _, _ -> reject st e (fun span -> Errors.not_to_enum span into)

and cast st e into (value : Typed.expr) ~at =
  let from = value.ty in
  match (from, into) with
  | Error, _ | _, Error -> invalid
  | _ when Ty.agrees from into -> value
  | (Integer _ | Floating _ | Bool | Enum _), (Integer _ | Floating _ | Bool)
  | (Pointer _ | Optional _), (Integer _ | Bool)
  | Nullptr, Bool
  | Integer _, Optional _ ->
      converted value into ~at
  | _, Void -> typed (Convert { value; at }) into
  | _ when Ty.coerces ~from:(source value) ~into -> coerce st e value ~into
  | (Optional _ | Nullptr | Integer _), Pointer _ ->
      reject st e (fun span -> Errors.casts_away_null span ~from ~into)
  | (Pointer _ | Optional _), (Pointer _ | Optional _)
    when Ty.forgets_null ~from ~into ->
      reject st e (fun span -> Errors.casts_away_inner_null span ~from ~into)
  | (Pointer _ | Optional _), (Pointer _ | Optional _)
    when Ty.points_to_function from = Ty.points_to_function into ->
      typed (Coerce value) into
  | _ ->
      reject st e (fun span ->
          Errors.no_conversion span ~from:(source value) ~into)

and braced st b ~(expected : Ty.t) =
  match (expected, span b) with
  | (Struct id | Union id), Some _
    when List.is_empty (Expr_braced.items b)
         && Option.is_none (without_zero st id) ->
      typed Zeroes expected
  | (Struct id | Union id), Some span -> braced_members st b span expected id
  | Enum_union id, Some span -> braced_case st b span id
  | Array { element; length }, Some span ->
      braced_array st b span expected element ~length
  | Slice element, Some _ ->
      typed (Slice_literal (elements st b element.ty)) expected
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Abstract _ ),
      Some span ) ->
      values_alone st (Expr_braced.items b);
      report st (Errors.braced_scalar span expected);
      invalid
  | Error, _ | _, None ->
      values_alone st (Expr_braced.items b);
      invalid

and braced_array st b span ty element ~length =
  let items = Expr_braced.items b in
  let given = List.length items in
  let has_zero = Ty.has_zero (structs st) (enums st) element in
  if given = 0 && has_zero then typed Zeroes ty
  else if given < length then (
    values_alone st items;
    report st (Errors.missing_elements span ty ~given ~length ~has_zero);
    invalid)
  else if given > length then (
    excess_elements st items ty element ~left:length;
    invalid)
  else typed (Elements (elements st b element)) ty

(* More values than elements. Where the inner braces are left out, as C allows,
   a value is for a part of an element, and which are too many is not known. *)
and excess_elements st items ty element ~left =
  match items with
  | [] -> ()
  | extra :: _ when left = 0 ->
      values_alone st items;
      Ast.span extra
      |> Option.iter (fun span -> report st (Errors.too_many_elements span ty))
  | item :: rest -> (
      match given_element st element item with
      | Some _ -> excess_elements st rest ty element ~left:(left - 1)
      | None -> values_alone st rest)

and elements st b element =
  Expr_braced.items b |> List.map (element_value st element)

and element_value st element item =
  given_element st element item |> Option.value ~default:invalid

(* [None] when the item was reported as one that is not implemented, after which
   the element that comes next is not known. *)
and given_element st element item =
  match Init_item.designators item with
  | [] -> member_value st item element
  | _ :: _ ->
      ignore (sub st ~expected:Error (Init_item.value item));
      not_implemented_at st item "designators of elements are"

(* The values of a braced initializer whose types are not known. *)
and values_alone st items =
  List.iter
    (fun item -> ignore (sub st ~expected:Error (Init_item.value item)))
    items

and braced_members st b span ty id =
  let items = Expr_braced.items b in
  let given, _ =
    items
    |> List.fold
         ~init:([], Known (positions st ty))
         (fun (given, rest) item ->
           match initialized st ty id item ~rest ~given with
           | Some (path, value) ->
               ((path, value) :: given, Known (left_after st ty path ~rest))
           | None -> (given, Unknown))
  in
  let given = List.rev given in
  let any_reported = List.compare_lengths given items <> 0 in
  match (missing_in st ty given, ty) with
  | [], _ ->
      let values = List.map (fun (_, value) -> value) given in
      let places = List.mapi (fun index (path, _) -> (path, index)) given in
      typed (Members { values; layout = layout st ty places }) ty
  (* What was reported may have been for one of them. *)
  | _ :: _, _ when any_reported -> invalid
  | _ :: _, Union _ when List.is_empty items ->
      report st
        (Errors.no_member_given span ty ~without_zero:(without_zero st id));
      invalid
  | (_ :: _ as names), _ ->
      report st
        (Errors.missing_members span ty names ~is_empty:(List.is_empty items)
           ~without_zero:(without_zero st id));
      invalid

(* One designated case, which the enum union then holds. *)
and braced_case st b span id =
  let ty : Ty.t = Enum_union id in
  let rejected diagnostic =
    values_alone st (Expr_braced.items b);
    report st diagnostic;
    invalid
  in
  match Expr_braced.items b with
  | [] -> rejected (Errors.case_not_named span ty)
  | [ item ] -> designated_case st b item span ty id
  | _ :: second :: _ ->
      let at = Option.value (Ast.span second) ~default:span in
      rejected (Errors.several_cases at ty)

and designated_case st b item span ty id =
  let rejected () =
    values_alone st (Expr_braced.items b);
    invalid
  in
  match Init_item.designators item with
  | [ designator ] -> (
      match designated st ty id designator with
      | Some { member; slot; _ } -> case_of st item ty member slot.ty
      | None -> rejected ())
  | [] ->
      report st (Errors.case_not_named span ty);
      rejected ()
  | _ :: _ :: _ ->
      ignore (not_implemented_at st item "nested designators are");
      rejected ()

and case_of st item ty case (payload : Ty.t) =
  match (payload, Init_item.value item) with
  | Void, Some (Expr_braced inner) when List.is_empty (Expr_braced.items inner)
    ->
      typed (Case_of { case; payload = None }) ty
  | Void, Some e ->
      (match e with
      | Expr_braced inner -> values_alone st (Expr_braced.items inner)
      | _ -> ignore (infer st (Some e)));
      reject st e (Errors.payload_of_void case)
  | _, _ ->
      member_value st item payload
      |> Option.fold ~none:invalid ~some:(fun payload ->
          typed (Case_of { case; payload = Some payload }) ty)

(* The member that an item gives a value, and the value. [None] when the item
   was reported, after which the member that comes next is not known. *)
and initialized st ty id item ~rest ~given =
  let position =
    match Init_item.designators item with
    | [] -> positional st ty item ~rest ~given
    | [ designator ] ->
        designated st ty id designator
        |> Option.map (fun { through; member; slot } ->
            let path = List.map (fun (member, _) -> member) through in
            { path = path @ [ member ]; slot })
    | _ :: _ :: _ -> not_implemented_at st item "nested designators are"
  in
  let rejected () =
    ignore (sub st ~expected:Error (Init_item.value item));
    None
  in
  match position with
  | None -> rejected ()
  | Some { path; slot } -> (
      match clash st ty path given with
      | Distinct ->
          member_value st item slot.ty
          |> Option.map (fun value -> (path, given_to path value item))
      | Same_member ->
          ignore (rejected ());
          not_implemented_at st item "giving a member a second value is"
      | Same_union union ->
          span item
          |> Option.iter (fun span ->
              report st (Errors.several_members span union));
          rejected ())

and given_to path value item =
  match (List.rev path, span item) with
  | member :: _, Some at -> fitted member value ~at
  | _ -> value

(* C lets the braces of a member or an element that is a struct or an array be
   left out. *)
and member_value st item (ty : Ty.t) =
  match (ty, Init_item.value item) with
  | _, None -> Some invalid
  | _, Some e when can_be_braced e -> Some (expr st ~expected:ty e)
  | ( (Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _),
      Some e ) -> (
      let found = infer_present st e in
      match found.ty with
      | Struct _ | Union _ | Enum_union _ | Array _ | Slice _ | Error ->
          Some (require st e ~expected:ty found)
      | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Abstract _ ->
          not_implemented_at st item "leaving out inner braces is")
  | _, Some e -> Some (expr st ~expected:ty e)

(* As in C, a value with no designator is for the member after the last one. *)
and positional st ty item ~rest ~given =
  match rest with
  | Known (next :: _) -> Some next
  | Known [] ->
      span item
      |> Option.iter (fun span ->
          report st
            (match (ty, given) with
            | Ty.Union _, _ :: _ -> Errors.several_members span ty
            | _ -> Errors.too_many_members span ty));
      None
  | Unknown -> None

and designated st ty id designator =
  match Designator.designation designator with
  | Some (Designate_member token) -> (
      match Token.name token with
      | None -> None
      | Some name -> (
          match find_member st id name with
          | Some found -> Some found
          | None ->
              report st
                (match ty with
                | Ty.Enum_union _ -> Errors.no_case token.span name ty
                | _ -> Errors.no_member token.span ~name ty);
              None))
  | Some (Designate_index _) ->
      not_implemented_at st designator "designators of elements are"
  | None -> None

(* Something used as true or false. Where control goes on from is one of the
   outcomes. *)
and condition st e : Typed.expr * outcomes =
  match Option.map without_parens e with
  | Some (Expr_prefix p) when Expr_prefix.op p = Some Not ->
      let operand, { holds; fails } = condition st (Expr_prefix.operand p) in
      (typed (Not operand) Bool, { holds = fails; fails = holds })
  | Some (Expr_binary b) when Expr_binary.op b = Some And ->
      let lhs, first = condition st (Expr_binary.lhs b) in
      Flow.go_on st.flow first.holds;
      let rhs, second = condition st (Expr_binary.rhs b) in
      let fails = Flow.either first.fails second.fails in
      (typed (And (lhs, rhs)) Bool, { second with fails })
  | Some (Expr_binary b) when Expr_binary.op b = Some Or ->
      let lhs, first = condition st (Expr_binary.lhs b) in
      Flow.go_on st.flow first.fails;
      let rhs, second = condition st (Expr_binary.rhs b) in
      let holds = Flow.either first.holds second.holds in
      (typed (Or (lhs, rhs)) Bool, { second with holds })
  | Some _ | None ->
      let condition = simple_condition st e in
      (condition, simple_outcomes st condition)

and simple_condition st e =
  let value : Typed.expr = truth_in (value st e) in
  match (value.ty, e) with
  | ( (( Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
       | Slice _ ) as ty),
      Some e ) ->
      reject st e (fun span -> Errors.not_a_condition span ty)
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ),
      _ ) ->
      value

(* A condition whose value is what is wanted. *)
and truth_value st e =
  let value, outcomes = condition st (Some e) in
  Flow.go_on st.flow (Flow.either outcomes.holds outcomes.fails);
  value

(* The condition and the branches of a `?:`, each branch checked with what the
   condition says. *)
and each_branch st c ~check =
  let condition, { holds; fails } = condition st (Expr_cond.condition c) in
  let then_, else_ =
    Flow.branch st.flow
      (holds, fun () -> check (Expr_cond.then_ c))
      (fails, fun () -> check (Expr_cond.else_ c))
  in
  (condition, then_, else_)

(* What a `switch` is on, which can be in a place. *)
and selection st = function
  | None -> (invalid, None)
  | Some e -> (
      match locate st e with
      | In_place (_, { qualifiers; _ }) as located ->
          (load located, Some qualifiers)
      | (Function_at _ | Value _) as located -> (load located, None))

and value st e =
  let value : Typed.expr = infer st e in
  match (value.ty, e) with
  | Void, Some e -> reject st e Errors.not_a_value
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ),
      _ ) ->
      value

and prefix_arithmetic st e p op =
  let at = operator_span p in
  let value = promote (infer st (Expr_prefix.operand p)) ~at in
  match op with
  | `Bit_not ->
      arithmetic st e ~on:(Integers { operator = "~" }) (Bit_not value) value.ty
      |> folded value
  | `Negate ->
      arithmetic st e ~on:Numbers (Negate { operand = value; at }) value.ty
      |> folded value
  | `Plus -> arithmetic st e ~on:Numbers value.desc value.ty

and prefix st e p =
  let step direction value =
    step st (Expr_prefix.operand p) ~at:(operator_span p) direction value
  in
  match Expr_prefix.op p with
  | Some Plus -> prefix_arithmetic st e p `Plus
  | Some Negate -> prefix_arithmetic st e p `Negate
  | Some Bit_not -> prefix_arithmetic st e p `Bit_not
  | Some Not -> truth_value st e |> int_of_truth e
  | Some Pre_increment -> step Typed.Up Typed.After
  | Some Pre_decrement -> step Typed.Down Typed.After
  | Some Address_of -> address_of st (Expr_prefix.operand p)
  | Some Dereference -> load (locate st e)
  | None -> invalid

and postfix st e p =
  let step direction value =
    step st (Expr_postfix.operand p) ~at:(operator_span p) direction value
  in
  match Expr_postfix.op p with
  | Some Post_increment -> step Typed.Up Typed.Before
  | Some Post_decrement -> step Typed.Down Typed.Before
  | Some Assert_present ->
      let operand = Expr_postfix.operand p in
      infer st operand
      |> assert_present st e ~written:operand ~at:(operator_span p)
  | None -> invalid

and assert_present st e ~written ~at (value : Typed.expr) =
  match value.ty with
  | Optional ty -> typed (Assert_present { pointer = value; at }) ty
  | Pointer _ ->
      report_written st written Errors.unused_assertion;
      value
  | Error -> invalid
  | ( Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
    | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ ) as ty
    ->
      reject st e (fun span -> Errors.not_optional span ~operator:"!" ty)

(* The place of something read and then assigned to. *)
and changed st e =
  match (target st e, Uses.named st.resolved e) with
  | Some _, Some symbol when Flow.is_unset st.flow symbol ->
      ignore (locate st e);
      None
  | target, _ -> target

and step st operand ~at direction value =
  match operand with
  | None -> invalid
  | Some e -> (
      match changed st e with
      | None -> invalid
      | Some (target, ty) ->
          arithmetic st e ~on:Numbers (Step { target; direction; value; at }) ty
      )

and binary st e b =
  let lhs = Expr_binary.lhs b and rhs = Expr_binary.rhs b in
  match Option.map classify (Expr_binary.op b) with
  | None -> invalid
  | Some (Logical_and | Logical_or) -> truth_value st e |> int_of_truth e
  | Some Default -> default st e (infer st lhs) ~written:lhs rhs
  | Some (Arithmetic op) ->
      binary_arithmetic st e op lhs rhs ~at:(operator_span b)
  | Some (Comparison op) ->
      comparison st e op lhs rhs ~at:(operator_span b) |> int_of_truth e

and binary_arithmetic st e op lhs rhs ~at =
  let left = infer st lhs in
  let right = infer st rhs in
  match (lhs, rhs) with
  | _ when is_pointer left.ty || is_pointer right.ty -> pointer_arithmetic st e
  | Some lhs, Some rhs ->
      operation st op ~at
        { written = lhs; value = left }
        { written = rhs; value = right }
      |> Option.fold ~none:invalid ~some:(fun { lhs; rhs; computed_in } ->
          typed (Arith { op; lhs; rhs; at }) computed_in)
  | None, _ | _, None -> invalid

(* [rhs] is evaluated only when [value] is null. *)
and default st e (value : Typed.expr) ~written:lhs rhs =
  let present = Flow.here st.flow in
  let default = infer st rhs in
  Flow.go_on st.flow (Flow.either present (Flow.here st.flow));
  let gives ty written ~expected =
    let default = require st written ~expected default in
    match default.ty with
    | Error -> invalid
    | _ -> typed (Default { value; default }) ty
  in
  match (value.ty, rhs) with
  | Error, _ | _, None -> invalid
  | (Optional present as optional), Some written ->
      let gives_present =
        Ty.agrees present default.ty
        || Ty.coerces ~from:(source default) ~into:present
      in
      let ty = if gives_present then present else optional in
      gives ty written ~expected:ty
  | (Pointer _ as present), Some written ->
      report_written st lhs Errors.unused_default;
      gives present written ~expected:(Optional present)
  | ( (( Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
       | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ ) as
       ty),
      Some _ ) ->
      reject st e (fun span -> Errors.not_optional span ~operator:"??" ty)

and comparison st e op lhs rhs ~at =
  let operator = Operator.compare_text op in
  let left = infer st lhs in
  let right = infer st rhs in
  let left, right =
    match (op, left.ty, right.ty) with
    | (Eq | Ne), Pointer _, Nullptr -> (never_null st op lhs left, right)
    | (Eq | Ne), Nullptr, Pointer _ -> (left, never_null st op rhs right)
    | _ -> (left, right)
  in
  let lhs, rhs, (ty : Ty.t) = common_type st e ~operator left right ~at in
  match ty with
  | Integer _ | Floating _ | Bool | Enum _ ->
      typed (Compare (op, lhs, rhs)) Bool
  | Pointer _ | Optional _ | Nullptr -> (
      match op with
      | Eq | Ne -> typed (Compare (op, lhs, rhs)) Bool
      | (Lt | Gt | Le | Ge) when Ty.points_to_function ty ->
          reject st e (fun span -> Errors.functions_in_order span ~operator)
      | Lt | Gt | Le | Ge ->
          reject st e (fun span ->
              Diagnostic.not_implemented span "the order of pointers is"))
  | Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
  | Slice _ ->
      reject st e (fun span -> Errors.not_comparable span ~operator ty)
  | Void -> reject st e Errors.not_a_value
  | Error -> typed Invalid Bool

(* A `T*` that is compared to `nullptr` is compared as a `T*?`. *)
and never_null st op written (value : Typed.expr) =
  report_written st written
    (Errors.known_comparison
       ~holds:
         (match op with Operator.Ne -> true | Eq | Lt | Gt | Le | Ge -> false));
  written
  |> Option.fold ~none:value ~some:(fun e ->
      coerce st e value ~into:(Optional value.ty))

(* Numbers convert as for arithmetic. Of others, one operand coerces to the type
   of the other, as C has it for pointers. *)
and common_type st e ~operator (lhs : Typed.expr) (rhs : Typed.expr) ~at =
  match (lhs.ty, rhs.ty) with
  | Error, _ | _, Error -> (lhs, rhs, Ty.Error)
  | a, b when Ty.is_arithmetic a && Ty.is_arithmetic b ->
      usual_conversions lhs rhs ~at
  | a, b when Ty.agrees a b -> (lhs, rhs, a)
  | _, b when Ty.coerces ~from:(source lhs) ~into:b ->
      (coerce st e lhs ~into:b, rhs, b)
  | a, _ when Ty.coerces ~from:(source rhs) ~into:a ->
      (lhs, coerce st e rhs ~into:a, a)
  | _ ->
      ignore
        (reject st e (fun span ->
             Errors.operands_differ span ~operator ~lhs:(source lhs)
               ~rhs:(source rhs)));
      (lhs, rhs, Error)

and conditional st e c =
  let condition, then_, else_ = each_branch st c ~check:(infer st) in
  let then_, else_, ty =
    match (then_.ty, else_.ty) with
    | (Pointer _ as pointer), Nullptr | Nullptr, (Pointer _ as pointer) ->
        let ty = Ty.Optional pointer in
        (typed (Coerce then_) ty, typed (Coerce else_) ty, ty)
    | _ -> common_type st e ~operator:"?:" then_ else_ ~at:(operator_span c)
  in
  typed (Conditional { condition; then_; else_ }) ty

(* `(T)(x)` is a cast if `T` is a type. *)
and call st c =
  match Expr_call.callee c |> Option.and_then (type_in_parens st) with
  | Some (parens, ty) ->
      cast_call st c
        (converted_to st (Operand_either ty))
        ~at:(operator_span parens)
  | None -> call_value st c

and cast_call st c into ~at =
  match Expr_call.args c with
  | [ operand ] -> infer_present st operand |> cast st (Expr_call c) into ~at
  | [] | _ :: _ :: _ ->
      arguments_alone st c;
      reject st (Expr_call c) Errors.cast_operands

and call_value st c =
  match Option.map without_parens (Expr_call.callee c) with
  | None -> invalid
  | Some written -> (
      let callee = called st written |> load in
      let rejected diagnostic =
        arguments_alone st c;
        reject st written diagnostic
      in
      match callee.ty with
      | Pointer { ty = Function signature; _ } ->
          call_sized st c written callee signature
      | Optional (Pointer { ty = Function _; _ }) as ty ->
          rejected (fun span -> Errors.optional_function span ty)
      | Error ->
          arguments_alone st c;
          invalid
      | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ ->
          rejected (fun span -> Errors.not_a_function span callee.ty))

(* [x.f(a)] calls the member [f] if there is one. *)
and called st written =
  match misread_cast st written with
  | Some (at, diagnostic) -> Value (reject st at diagnostic)
  | None -> called_as_read st written

and called_as_read st written =
  match written with
  | Expr_field f -> (
      match (Expr_field.base f, Expr_field.name f) with
      | Some base, Some token ->
          let located = locate st base in
          if is_method st token (located_ty located) then
            Value
              (reject st written (fun span ->
                   Diagnostic.not_implemented span "method calls are"))
          else member_at st base token located
      | _ -> Value invalid)
  | _ -> locate st written

(* The arguments of a call whose function is not known. *)
and arguments_alone st c =
  Expr_call.args c |> List.iter (fun e -> ignore (expr st ~expected:Error e))

(* What is passed and returned by value must have a size. *)
and call_sized st c written callee signature =
  match
    List.find_map (incomplete st) (signature.result :: signature.params)
  with
  | Some diagnostic ->
      arguments_alone st c;
      reject st written diagnostic
  | None -> call_function st c callee signature

(* The arguments after the last parameter are for the `...`. *)
and arguments st params args =
  match (params, args) with
  | expected :: params, e :: args ->
      let value = expr st ~expected e in
      value :: arguments st params args
  | [], args -> List.map (variable_argument st) args
  | _ :: _, [] -> []

and variable_argument st e =
  let found = value st (Some e) in
  match found.ty with
  | Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Error ->
      found
  | (Array _ | Slice _ | Abstract _ | Void) as ty ->
      reject st e (fun span -> Errors.not_for_c span ty)

and call_function st c callee signature =
  let args = Expr_call.args c in
  if Ty.has_unknown_params signature then (
    arguments_alone st c;
    typed Invalid signature.result)
  else if not (takes signature args) then (
    arguments_alone st c;
    span c
    |> Option.iter (fun span ->
        report st
          (Errors.argument_count span ~signature ~found:(List.length args)));
    typed Invalid signature.result)
  else
    let args = arguments st signature.params args in
    typed (Call { callee; args }) signature.result
