(* The interface explains what each way of checking an expression is for. This is
   the order of the file:

   Literals, Names, Members       what a token or a name stands for
   Expressions, Arithmetic        helpers that work on typed expressions:
                                  conversions, and what a condition says
   Braced initializers            the data structures for them
   let rec expr ... call          one function for each kind of syntax. They
                                  are in one group, as each can contain any
                                  other.

   Three of the group are the entries to the rest:

     expr            a type is required
       |
     infer           the type is found: a function for each kind of syntax
       |
     locate          for a name, a member, an element or what a pointer points
                     to: finds the place, which [load] then reads *)

open Ast
open State

let ( let* ) = Result.bind

(* Literals *)

type literal =
  | Number of Literal.t
  | Boolean of bool
  | Null_pointer
  | Strings of string_literal list  (** next to each other, to be joined *)

and string_literal = { prefix : Token.string_prefix; text : string }

let string_literal : Token.t -> string_literal option = function
  | { kind = String { prefix; text }; _ } -> Some { prefix; text }
  | _ -> None

(* The type of an element of a string with this prefix. *)
let unit_type (st : State.t) : Token.string_prefix -> Integer.t = function
  | Plain | C_string -> Plain_char st.target.char
  | Utf8 -> Ranked (Char, Unsigned)
  | Utf16 -> Ranked (Short, Unsigned)
  | Utf32 -> Ranked (Int, Unsigned)
  | Wide -> st.target.wchar

let literal (st : State.t) l =
  let tokens = Expr_lit.tokens l in
  match List.map (fun (t : Token.t) -> t.kind) tokens with
  | [ Int_const text ] -> Number (Literal.integer text)
  | [ Float_const text ] ->
      Number (Literal.floating text ~long_double:st.target.long_double)
  | [ Char_const { prefix; text } ] ->
      Number (Literal.character text ~prefix ~unit_type:(unit_type st prefix))
  | [ True ] -> Boolean true
  | [ False ] -> Boolean false
  | [ Nullptr ] -> Null_pointer
  | String _ :: _ -> Strings (List.filter_map string_literal tokens)
  | _ -> failwith "a literal of another kind"

let whole_value st e (whole : Literal.whole) =
  match Literal.integer_type whole with
  | Some ty -> typed (expr_span e) (Int whole.value) (Integer ty)
  | None -> reject st e Errors.integer_too_large

let real_value st e ({ digits; ty } : Literal.real) =
  let value = Floating.of_literal ty digits in
  if Floating.is_finite value then
    typed (expr_span e) (Floating value) (Floating ty)
  else reject st e (fun span -> Errors.literal_too_large span (Floating ty))

let number st e : Literal.t -> Typed.expr = function
  | Number (Whole whole) -> whole_value st e whole
  | Number (Real real) -> real_value st e real
  | Malformed -> invalid (expr_span e)
  | Wrong error -> reject st e (fun span -> Text.malformed span error)
  | Not_implemented what ->
      reject st e (fun span -> Diagnostic.not_implemented span what)

(* Each literal is decoded alone, so that an escape ends with it. *)
let units_of width strings =
  strings
  |> List.fold ~init:(Ok []) (fun units { text; _ } ->
      Result.bind units (fun units ->
          Text.units width text
          |> Result.map (fun more -> List.rev_append more units)))
  |> Result.map (fun units -> Iarray.of_list (List.rev units))

let string_of_prefix st e prefix strings =
  let element = unit_type st prefix in
  let slot = Ty.mutable_ (Integer element) |> Ty.inside Ty.read_only in
  let ty =
    match (prefix : Token.string_prefix) with
    | C_string -> Ty.pointer_to slot
    | Plain | Utf8 | Utf16 | Utf32 | Wide -> Ty.slice_of slot
  in
  match units_of (Text.width_of element) strings with
  | Ok units -> typed (expr_span e) (Text units) ty
  | Error error -> reject st e (fun span -> Text.malformed span error)

let string st e strings =
  match strings with
  | { prefix; _ } :: rest
    when List.for_all
           (fun (other : string_literal) -> other.prefix = prefix)
           rest ->
      string_of_prefix st e prefix strings
  (* The parser has reported prefixes that differ. *)
  | _ -> invalid (expr_span e)

(* Names *)

type name =
  | Local_or_global of Ty.slot
  | Function_name of Ty.signature
  | Constant_name of Interface.constant
  | Expression_name of { slot : Ty.slot; gives : Interface.gives }
  | Type_name

(* What a symbol is. [None] when its declaration has been reported. *)
let kind_of (st : State.t) symbol ~used_at =
  let declared ({ kind; _ } : Interface.value) =
    match kind with
    | Variable slot -> Local_or_global slot
    | Constant constant -> Constant_name constant
    | Function { signature; _ } -> Function_name signature
    | Expression { slot; gives } -> Expression_name { slot; gives }
  in
  match
    (Symbols.find_opt symbol st.locals, Symbols.find_opt symbol st.constants)
  with
  | Some slot, _ -> Some (Local_or_global slot)
  | None, Some (Evaluated constant) ->
      Option.map (fun constant -> Constant_name constant) constant
  (* The initializer is checked with a state of its own. *)
  | None, Some (Being_evaluated _) ->
      failwith "a constant that is used while it is evaluated"
  | None, None when is_type st symbol -> Some Type_name
  | None, None -> st.declarations.value symbol ~used_at |> Option.map declared

(* Whether a name is what a call calls, as `f` in `f(1)`, or is used in any
   other way, as `f` in `g(f)`. *)
type use = Called | As_value

(* Reports a use of something `static` of a C header that is in another C file
   than this code. [symbol] can be of a module like `own` after `module own :
   Counts = h;`.

   What it is there is not known yet in a `constexpr` function that is checked
   while the file is read. Only a function that is used as a value needs it then:
   a call of one is an error, as a module type has no `constexpr` functions, and
   so is a variable, and a constant has its value in the module type. *)
let report_other_copy (st : State.t) e symbol name use =
  let user, error =
    if State.is_in_functor st then
      (Interface.Static_of_header.Functors, Interface.Static_of_header.in_body)
    else (File st.module_id, Interface.Static_of_header.through_another_file)
  in
  let used_at = expr_span e in
  match (st.declarations.real_value symbol, name, use) with
  | Some real, _, _ ->
      st.declarations.value real ~used_at
      |> Option.and_then Interface.static
      |> Option.and_then
           (Interface.Static_of_header.other_copy user ~path:[]
              ~name:(Symbol.name symbol) real)
      |> Option.iter (fun other -> report_expr st e (error other))
  | None, Function_name _, As_value | None, Expression_name _, _ ->
      report_expr st e Errors.given_by_module_type_not_known
  | None, Function_name _, Called
  | None, (Local_or_global _ | Constant_name _ | Type_name), _ ->
      ()

let literal_of span (constant : Interface.constant) =
  match constant with
  | Integer_constant { ty; value } -> typed span (Int value) (Integer ty)
  | Floating_constant { ty; value; origin = _ } ->
      typed span (Floating value) (Floating ty)
  | Bool_constant value -> typed span (Bool value) Bool
  | Enumerator { enum; value } | Enum_constant { enum; value } ->
      typed span (Int value) (Enum enum)
  | C_string { element; units } ->
      typed span (Text units) (Interface.c_string element)
  | Null -> typed span Null Nullptr

let without_parens = Uses.without_parens

let takes ({ params; is_variadic; _ } : Ty.signature) args =
  let compared = Int.compare (Iarray.length args) (Iarray.length params) in
  if is_variadic then compared >= 0 else compared = 0

(* The symbol that an expression names, if it is a name alone, and what it is. *)
let named (st : State.t) e =
  Uses.named st.resolved e
  |> Option.and_then (fun symbol ->
      let used_at = expr_span (Uses.without_parens e) in
      kind_of st symbol ~used_at |> Option.map (fun kind -> (symbol, kind)))

(* What `&` on [e] reports when [e] has no place. A constant that Clam declares,
   other than an enumerator, is `constexpr`: C23 gives it an address, as it is
   an object. A macro of a C header has no address, as in C. *)
let no_address_of (st : State.t) e =
  let of_constant : Interface.constant -> _ = function
    | Integer_constant _ | Floating_constant _ | Bool_constant _
    | Enum_constant _ | C_string _ | Null ->
        Errors.address_of_constexpr
    | Enumerator _ -> Errors.no_address
  in
  let of_value : Interface.value option -> _ = function
    | Some { kind = Constant constant; linkage = Native } ->
        of_constant constant
    | Some { kind = Constant _; linkage = C_symbol | C_header _ }
    | Some { kind = Function _ | Variable _ | Expression _; _ }
    | None ->
        Errors.no_address
  in
  match Uses.named st.resolved e with
  | None -> Errors.no_address
  | Some symbol -> (
      match Symbols.find_opt symbol st.constants with
      | Some (Evaluated (Some constant)) -> of_constant constant
      | Some (Evaluated None | Being_evaluated _) -> Errors.no_address
      | None ->
          let used_at = expr_span (Uses.without_parens e) in
          of_value (st.declarations.value symbol ~used_at))

(* Members *)

(* The values that a bit-field has, if they are not all of its type's: 0 to 7 for
   `unsigned mode : 3`. They are those of [laid_out_as], the type that C is
   given, as a C enum's bits have another sign than its type. *)
let range_of ({ slot; bits; _ } : Ty.member) =
  match (bits, slot.ty) with
  | Some { width; laid_out_as = Integer laid_out_as }, Integer ty
    when width > 0 && width < Integer.width ty ->
      Some (Integer.bit_field_range laid_out_as ~bits:width)
  | _ -> None

let typed_member index ({ name; bits; is_unaligned; _ } as member : Ty.member) =
  let is_bit_field = Option.is_some bits in
  { Typed.index; name; is_bit_field; range = range_of member; is_unaligned }

let in_range range (value : Typed.expr) ~at =
  match value.ty with
  | Integer _ -> typed value.span (In_range { value; range; at }) value.ty
  | _ -> value

type found = {
  through : (Typed.member * Ty.slot) list;
  member : Typed.member;
  slot : Ty.slot;
  body_id : Ty.Body_id.t;  (** of the struct or union that has [member] *)
}

let rec find_member st id name =
  Ty.all_members (structs st) id
  |> Iarray.find_mapi (fun index ({ slot; _ } as member : Ty.member) ->
      match (member.name, slot.ty) with
      | Some other, _ when String.equal other name ->
          Some
            {
              through = [];
              member = typed_member index member;
              slot;
              body_id = id;
            }
      | None, (Struct inner | Union inner) ->
          find_member st inner name
          |> Option.map (fun found ->
              let through = (typed_member index member, slot) in
              { found with through = through :: found.through })
      | (Some _ | None), _ -> None)

let note_member st name = function
  | Some { body_id; member = { index; _ }; _ } ->
      name_member st name { body_id; index }
  | None -> ()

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

(* The array [array] as a slice of all of it, as in `int[] all = xs;`. A slice
   points to the elements, so they must be in a place. The [Load] of the array is
   taken off again, as it is pointed to and not read.

   If `xs` is an `int[3]` and a `const int[]` is needed, the slice is made first
   and then coerced: Coerce (Part (In_array xs)). *)
let whole_array st e (array : Typed.expr) ~into =
  match array.kind with
  | Load { place; _ } when is_unaligned place array.ty ->
      reject st e Errors.address_of_unaligned
  | Load { place; slot = { ty = Array { element; length }; _ } as whole } ->
      let base = Typed.In_array { place; length } in
      let at = expr_span e in
      let ty =
        Parts.element (layout_of_complete st) ~array:whole element
        |> Ty.slice_of
      in
      let part = Typed.Part { base; low = None; high = None; at } in
      let slice = typed array.span part ty in
      if Ty.agrees ty into then slice else typed array.span (Coerce slice) into
  | _ -> reject st e Errors.slice_of_value

(* What a value converts from. A slice of an array points to where the array was
   read from, so it needs the access to that, and its elements have the alignment
   that they have there. Any other value is a copy. *)
let source st (value : Typed.expr) : Ty.slot =
  match (value.kind, value.ty) with
  | Load { slot; _ }, Array { element; _ } ->
      let { alignment; _ } : Ty.slot =
        Parts.element (layout_of_complete st) ~array:slot element
      in
      Ty.aligned alignment slot
  | _ -> Ty.mutable_ value.ty

let coerce st e (value : Typed.expr) ~into =
  match (value.ty, into) with
  | Array _, Ty.Slice _ -> whole_array st e value ~into
  | _ -> typed value.span (Coerce value) into

(* Arithmetic *)

(* [e], which does something to [operand]. If that is a literal, so is the
   result:

     -1                    Int -1, and not Negate (Int 1)
     double d = 1;         Floating 1.0, and not Convert (Int 1)

   `1 + 1` is not folded: only a conversion and an operator with one operand
   are. *)
let folded (operand : Typed.expr) (e : Typed.expr) =
  match operand.kind with
  | Int _ | Floating _ | Bool _ -> (
      match Constant.eval e with
      | Ok (Int_value { value; _ }) -> typed e.span (Int value) e.ty
      | Ok (Floating_value { value; _ }) -> typed e.span (Floating value) e.ty
      | Ok (Bool_value b) -> typed e.span (Bool b) e.ty
      | Ok _ | Error _ -> e)
  | _ -> e

(* The `bool` that a number was made from, which is as true as the number.

   As in C, `a < b` is an `int`, so it is checked to be Convert (Compare a b). In
   `if (a < b)` the conversion has no use. It would also hide the comparison from
   [simple_outcomes], which looks for `p != nullptr`. *)
let truth_in (value : Typed.expr) =
  match value.kind with
  | Convert { value = { ty = Bool; _ } as truth; _ } -> truth
  | _ -> value

(* The number [value] in the type [into], as itself if it has that type. [span]
   is that of the conversion, if it is written. *)
let converted ?span (value : Typed.expr) (into : Ty.t) ~at =
  match (into, truth_in value) with
  | _ when Ty.agrees value.ty into -> value
  | Bool, ({ ty = Bool; _ } as truth) -> truth
  | _ ->
      let span = Option.value span ~default:value.span in
      folded value (typed span (Convert { value; at }) into)

let converted_at e value into = converted value into ~at:(expr_span e)

let int_of_truth e (truth : Typed.expr) =
  match truth.ty with
  | Bool -> converted_at e truth (Integer Integer.int)
  | _ -> truth

let member_read (value : Typed.expr) =
  match value.kind with
  | Load { place = Member (_, member); _ } | Member_of { member; _ } ->
      Some member
  | _ -> None

(* As C compilers have it, a bit-field is promoted by its width, whatever its
   type. For `unsigned mode : 3`, `flags.mode - 5` is computed as an `int`, which
   has 0 to 7, and can be negative. *)
let promoted_type (value : Typed.expr) : Ty.t =
  let unsigned = Integer.unsigned Integer.int in
  match member_read value with
  | Some { range = Some range; _ } when Integer.(has_all int) range ->
      Integer Integer.int
  | Some { range = Some range; _ } when Integer.has_all unsigned range ->
      Integer unsigned
  | Some _ | None -> Ty.promoted value.ty

let promote value ~at = converted value (promoted_type value) ~at

(* What an operator takes. *)
type operands = Numbers | Integers of { operator : string }

let operands_of op =
  match Floating.operator op with
  | Some _ -> Numbers
  | None -> Integers { operator = Operator.arith_text op }

let arithmetic st e ~on kind (ty : Ty.t) =
  match ty with
  | Integer _ | Bool -> typed (expr_span e) kind ty
  | Floating _ -> (
      match on with
      | Numbers -> typed (expr_span e) kind ty
      | Integers { operator } ->
          reject st e (fun span -> Errors.not_for_floating span ~operator ty))
  | Void -> reject st e Errors.not_a_value
  | (Pointer _ | Optional _) as ty when Ty.points_to_function ty ->
      reject st e (fun span -> Errors.no_arithmetic span ty)
  | Pointer _ | Optional _ -> pointer_arithmetic st e
  | Nullptr | Function _ | Enum _ | Struct _ | Union _ | Enum_union _
  | Abstract _ | Array _ | Slice _ ->
      reject st e (fun span -> Errors.no_arithmetic span ty)
  | Error -> invalid (expr_span e)

let usual_conversions lhs rhs ~at =
  let ty = Ty.common (promoted_type lhs) (promoted_type rhs) in
  (converted lhs ty ~at, converted rhs ty ~at, ty)

type side = { written : expr; value : Typed.expr }
type operation = { lhs : Typed.expr; rhs : Typed.expr; computed_in : Ty.t }

let operation st (op : Operator.arith) lhs rhs ~at =
  let is_number { written; value } =
    let checked =
      arithmetic st written ~on:(operands_of op) value.kind value.ty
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
  Option.iter (fun e -> report_expr st e diagnostic) written

(* A number that converts without a cast. *)
let converted_implicitly st e (found : Typed.expr) into =
  match Constant.eval found |> Result.map (Constant.conversion ~into) with
  | Ok (Becomes becomes) ->
      reject st e (fun span -> Errors.constant_does_not_fit span ~becomes into)
  | Ok Has_no_value ->
      reject st e (fun span -> Errors.constant_has_no_value span into)
  | Ok Fits | Error _ -> converted_at e found into

(* Whether [found] is a number of another type than [into], which is one of
   numbers too. *)
let converts_as_number (found : Typed.expr) ~into =
  (not (Ty.agrees into found.ty))
  && Ty.is_arithmetic into && Ty.is_arithmetic found.ty

let require_for st e ~asked_by ~expected (found : Typed.expr) =
  if Ty.agrees expected found.ty then found
  else if converts_as_number found ~into:expected then
    converted_implicitly st e found expected
  else if Ty.coerces ~from:(source st found) ~into:expected then
    coerce st e found ~into:expected
  else
    reject st e (fun span ->
        let found_at = source st found in
        Errors.mismatch span ~asked_by ~expected ~found:found_at
          ~lost_alignment:(Lost_alignment.between st ~expected ~found:found_at)
          ~is_null_constant:(Constant.is_null_constant found))

let require = require_for ~asked_by:Errors.Clam

(* As [require], for a bit-field that has the values in [range]. An integer is
   checked as it is, and then converted. For `unsigned char level : 3`:

     f.level = n;                      Convert (In_range n)
     f.level = (unsigned char)n;       In_range (Convert n)

   So an `n` of 256 fails in the first, and is 0 in the second. *)
let require_in_range st e ~expected range (found : Typed.expr) ~at =
  let value = require st e ~expected found in
  match (found.ty, value.ty) with
  | Integer _, Integer _ -> converted_at e (in_range range found ~at) expected
  | _ -> in_range range value ~at

(* What is known after a condition that holds, and after one that does not. *)
type outcomes = { holds : Flow.facts; fails : Flow.facts }

(* The variable an optional is loaded from, if something can be known of it
   until it is assigned to. There is none for these:

     s.next            a member, which another pointer to `s` can change
     *place            in the same way
     p, after &p       anywhere in the module
     a volatile p      each read can differ
     p of the module   any function can assign to it *)
let rec narrowable (st : State.t) (e : Typed.expr) =
  match (e.kind, e.ty) with
  | Coerce e, _ -> narrowable st e
  | ( Load
        {
          place = Variable symbol;
          slot = { access = { volatility = Stable; _ }; _ };
        },
      Optional _ )
    when Symbols.mem symbol st.locals
         && not (Symbol.Set.mem symbol (Lazy.force st.addressed)) ->
      Some symbol
  | _ -> None

let rec is_null (e : Typed.expr) =
  match e.kind with Null -> true | Coerce e -> is_null e | _ -> false

let compared_to_null st a b =
  if is_null b then narrowable st a
  else if is_null a then narrowable st b
  else None

(* A condition with no conditions in it. *)
let simple_outcomes (st : State.t) (condition : Typed.expr) =
  let here = Flow.here st.flow in
  let finds_present symbol = Flow.with_present symbol here in
  let found = Option.fold ~none:here ~some:finds_present in
  match condition.kind with
  | Compare { op = Ne; lhs; rhs; _ } ->
      { holds = found (compared_to_null st lhs rhs); fails = here }
  | Compare { op = Eq; lhs; rhs; _ } ->
      { holds = here; fails = found (compared_to_null st lhs rhs) }
  | _ -> { holds = found (narrowable st condition); fails = here }

(* What an expression is before it is used. The same `local.x` can be read,
   assigned to or pointed to, so [locate] finds where it is, and the caller says
   what is done there:

                       locate
              /          |          \
         In_place      Value      Function_at
     x, local.x, *p    make()     make
     p.x, xs[1]        make().x

     [load]            the place is read     itself        the pointer
     [address_of]      Address_of place      an error      the pointer
     [target]          the place             an error      an error

   `make()` returns a struct by value, so `make().x` is a part of a value that is
   in no place: it can be read, and nothing else. *)
type located =
  | Function_at of Typed.expr  (** a function, by a pointer to it *)
  | In_place of Typed.place * Ty.slot
  | Value of Typed.expr  (** in no place of its own, as what a call returns *)

type sequence =
  | Sequence of Typed.sequence * Ty.slot  (** and what each element is *)
  | Array_alone of Typed.expr * Ty.t  (** in no place of its own *)

(* The next types are for braced initializers. This is what happens to `b`:

     type Point = struct { int x; int y; };
     type Line = struct { Point from; Point to; };
     int one() { return 1; }
     int two() { return 2; }
     Line f(Line a) {
         Line b = { .to.x = one(), two(), .from = a.to };
         return b;
     }

   [filled] goes through the items. Each one is for a [position]. A designator
   says which, and without one it is the first of [rest], which is what comes
   after the last position. The value gets the next number, and [add] puts that
   number in the tree [given]:

     item             position    given after it                   rest
     .to.x = one()    to.x        to { x: 0 }                      to.y
     two()            to.y        to { x: 0, y: 1 }                none
     .from = a.to     from        from: 2, to { x: 0, y: 1 }       to

   Then [missing_in] looks for what has no value, and [layout] turns [given] into
   the shape of the whole. The result is

     Members { values = [ one(); two(); a.to ]; layout }

                  layout: Struct_of Line
                        /              \
                   Value_at 2       Struct_of Point
                                     /          \
                                Value_at 0   Value_at 1

   The values stay in the order written, as that is the order in which they are
   evaluated. *)

(* A part of a struct, a union or an array, and its type. *)
type part = { which : which; ty : Ty.t }
and which = Named of Typed.member | Numbered of int

(* What a braced initializer can give a value: a member or an element, or a
   member of an anonymous member, which the path goes through. *)
type position = { path : part list; ty : Ty.t }

(* What a value with no designator can be for, the next one first. It is a lazy
   sequence, as an array can have a million elements and most initializers name
   none. It is [Unknown] after an item that was reported. *)
type rest = Known of position Seq.t | Unknown

module Indices = Map.Make (Int)

(* What has a value so far: a whole, by the place of its value among the values,
   or the parts of one, by their indices. *)
type given = Whole of int | Parts of (part * given) Indices.t

type filled = {
  given : given;
  values : Typed.expr list;  (** the last one first *)
  count : int;  (** of the values *)
  rest : rest;
  is_reported : bool;  (** whether an item was *)
}

let pointee (pointer : Typed.expr) =
  match pointer.ty with
  | Pointer { pointee; _ } -> pointee
  | _ -> failwith "a function that nothing points to"

(* Who declares the parameters of what is called. *)
let declared_by (st : State.t) (callee : Typed.expr) : Errors.asked_by =
  match callee.kind with
  | Function symbol -> (
      match st.declarations.value symbol ~used_at:callee.span with
      | Some { linkage = C_header _; _ } -> C_header
      | Some { linkage = Native | C_symbol; _ } | None -> Clam)
  | _ -> Clam

(* The function whose name is called. What its attributes say is no part of its
   type, so nothing is known of one that is called through a pointer. *)
let named_callee (st : State.t) (callee : Typed.expr) =
  match callee.kind with
  | Function symbol -> (
      match st.declarations.value symbol ~used_at:callee.span with
      | Some { kind = Function function_; _ } -> Some (symbol, function_)
      | Some { kind = Variable _ | Constant _ | Expression _; _ } | None -> None
      )
  | _ -> None

let never_returns st callee =
  match named_callee st callee with
  | Some (_, { returns = Never_returns; _ }) -> true
  | Some (_, { returns = Returns; _ }) | None -> false

(* Reports a function that can only be called where [e] is not what is called. *)
let report_only_called (st : State.t) e = function
  | Function_at { kind = Function symbol; _ } ->
      let used_at = expr_span e in
      st.declarations.real_value symbol
      |> Option.and_then (fun real -> st.declarations.value real ~used_at)
      |> Option.and_then Interface.only_called
      |> Option.iter (fun type_in_c ->
          report_expr st e (fun span ->
              Errors.only_called span ~name:(Symbol.name symbol) ~type_in_c))
  | Function_at _ | In_place _ | Value _ -> ()

let located_ty = function
  | In_place (_, { ty; _ }) -> Ty.drop_outer_restrict ty
  | Value { ty; _ } -> ty
  | Function_at pointer -> pointee pointer

type slice_member = Length | First

let slice_member_of = function
  | "len" -> Some Length
  | "ptr" -> Some First
  | _ -> None

(* Whether [x.f(a)] can only be a method call, for the type of [x]: one with a
   module of its own that has no member of that name. *)
let rec is_method st (token : Token.t) (ty : Ty.t) =
  match (ty, Token.name token) with
  | Pointer { pointee; _ }, _ -> is_method st token pointee
  | (Struct id | Union id), Some name ->
      Option.is_none (without_size st ty)
      && Option.is_none (find_member st id name)
  | Slice _, Some name -> Option.is_none (slice_member_of name)
  | Abstract _, _ -> true
  | ( ( Integer _ | Floating _ | Bool | Void | Optional _ | Nullptr | Struct _
      | Union _ | Enum_union _ | Function _ | Enum _ | Array _ | Slice _ | Error
        ),
      _ ) ->
      false

(* Notes the use of a member that an item without a designator is for. [ty] is
   what the braces are for, and the path leads to the member from there. *)
let fill_by_place st (ty : Ty.t) item path =
  let rec last (ty : Ty.t) = function
    | [] -> None
    | [ { which = Named { index; name; _ }; ty = _ } ] -> (
        match ty with
        | Struct body_id | Union body_id ->
            Option.map (fun name -> (name, { Named.body_id; index })) name
        | _ -> None)
    | [ { which = Numbered _; ty = _ } ] -> None
    | (part : part) :: inside -> last part.ty inside
  in
  match (last ty path, Ast.span item) with
  | Some (name, member), Some value -> fill_member st ~value ~name member
  | Some _, None | None, _ -> ()

let without_zero st id =
  Ty.member_without_zero (structs st) ~has_zero:(has_zero st) id

(* Braced initializers of structs, unions and arrays *)

let index_of { which; _ } =
  match which with Named { index; _ } | Numbered index -> index

let elements_from first ~length ty =
  Seq.ints first
  |> Seq.take (length - first)
  |> Seq.map (fun index -> { which = Numbered index; ty })

let parts st (ty : Ty.t) =
  match ty with
  | Struct id | Union id ->
      Ty.members (structs st) id
      |> List.to_seq
      |> Seq.map (fun (index, (member : Ty.member)) ->
          {
            which = Named (typed_member index member);
            ty = Ty.drop_outer_restrict member.slot.ty;
          })
  | Array { element; length } -> elements_from 0 ~length element
  | _ -> failwith "the parts of another type"

let parts_after st (ty : Ty.t) part =
  match ty with
  | Union _ -> Seq.empty
  | Array { length; _ } -> elements_from (index_of part + 1) ~length part.ty
  | _ ->
      parts st ty
      |> Seq.drop_while (fun other -> index_of other <= index_of part)

let alone (part : part) = { path = [ part ]; ty = part.ty }

(* The positions after a path in a [ty], in order. As in C, first those left in
   the part that the path goes through. In

     type Path = struct { Point[2] ends; int width; };

   after .ends[0].x come:

     .ends[0].y      left in ends[0]
     .ends[1]        left in ends
     .width          left in the whole *)
let rec positions_after st (ty : Ty.t) = function
  | [] -> Seq.empty
  | (part : part) :: inner ->
      let within =
        positions_after st part.ty inner
        |> Seq.map (fun at -> { at with path = part :: at.path })
      in
      Seq.append within (parts_after st ty part |> Seq.map alone)

let same_part a b = index_of a = index_of b

(* What is left after the value for [path]. Most often the value is for the next
   one, and what is after it is known. Only a designator that goes elsewhere has
   to start again from its path. *)
let left_after st ty path ~rest =
  let next =
    match rest with Known rest -> Seq.uncons rest | Unknown -> None
  in
  match next with
  | Some (next, after) when List.equal same_part next.path path -> after
  | Some _ | None -> positions_after st ty path

type clash = Same_part | Same_union of Ty.t

(* Add the value at [index] for a path into a [ty], where [given] has the values
   so far. Two values cannot be for one place:

     { .to = p, .to.x = 1 }              Same_part: to is a whole already
     { .to.x = 1, .to = p }              Same_part: a part of to has a value
     { .whole = 1, .real = 2.0f }        Same_union: two members of a union *)
let rec add (ty : Ty.t) path index given =
  match (path, given) with
  | [], None -> Ok (Whole index)
  | [], Some _ | _ :: _, Some (Whole _) -> Error Same_part
  | part :: inside, (None | Some (Parts _)) -> (
      let others =
        match given with Some (Parts parts) -> parts | _ -> Indices.empty
      in
      let earlier = Indices.find_opt (index_of part) others in
      match (ty, earlier) with
      | Union _, None when not (Indices.is_empty others) ->
          Error (Same_union ty)
      | _ ->
          Option.map (fun (_, given) -> given) earlier
          |> add part.ty inside index
          |> Result.map (fun given ->
              Parts (Indices.add (index_of part) (part, given) others)))

let given_in part parts =
  Indices.find_opt (index_of part) parts |> Option.map (fun (_, given) -> given)

let step_to { which; _ } : Errors.step list =
  match which with
  | Named { name = Some name; _ } -> [ Member name ]
  | Named { name = None; _ } -> []
  | Numbered index -> [ Element index ]

(* What has no value, named as the reader would write it. [within] is the path to
   what is of type [ty].

     Line a = { .from.y = 1 };       from.x, to

   For `from`, which has a part, only the other part is missing. `to` has none,
   so it is missing as a whole. *)
let rec missing_in st (ty : Ty.t) given ~within : Errors.missing list =
  match (ty, given) with
  | _, Whole _ -> []
  | Array { length; _ }, Parts given ->
      missing_elements st given ~length ~within
  | Union _, Parts given -> (
      match Indices.choose_opt given with
      | Some (_, (part, given)) -> missing_in_part st part given ~within
      | None -> (
          match missing_members st ty given ~within with
          | [] -> []
          | names -> [ One_of names ]))
  | _, Parts given -> missing_members st ty given ~within

and missing_in_part st part given ~within =
  missing_in st part.ty given ~within:(within @ step_to part)

and missing_members st ty given ~within =
  parts st ty |> List.of_seq
  |> List.concat_map (fun (part : part) ->
      match (given_in part given, part.which) with
      | Some given, _ -> missing_in_part st part given ~within
      | None, Named { name = Some _; _ } ->
          [ Errors.Part (within @ step_to part) ]
      | None, (Named { name = None; _ } | Numbered _) ->
          missing_in_part st part (Parts Indices.empty) ~within)

(* The gaps between the elements that have a value, as ranges. For an `int[5]`
   with a [0] and a [4] it is one, from 1 to 3. *)
and missing_elements st given ~length ~within =
  let gap first next =
    if first < next then [ Errors.Elements { within; first; last = next - 1 } ]
    else []
  in
  let add index (part, given) (next, missing) =
    ( index + 1,
      missing_in_part st part given ~within :: gap next index :: missing )
  in
  let next, missing = Indices.fold add given (0, []) in
  gap next length :: missing |> List.rev |> List.concat

(* The shape of the whole, when nothing is missing from [given]. See the drawing
   above. *)
let rec layout st (ty : Ty.t) given : Typed.layout =
  match (ty, given) with
  | _, Whole index -> Value_at index
  | Array { element; _ }, Parts given ->
      Array_of (element, element_layouts st given)
  | Union id, Parts given when not (Indices.is_empty given) -> (
      match Indices.choose given with
      | _, ({ which = Named member; ty }, given) ->
          Union_of (id, member, layout st ty given)
      | _, ({ which = Numbered _; _ }, _) -> failwith "an element of a union")
  (* A union with nothing given has no members. *)
  | (Struct id | Union id), Parts given ->
      let layout_of (part : part) =
        given_in part given
        |> Option.value ~default:(Parts Indices.empty)
        |> layout st part.ty
      in
      Struct_of (id, parts st ty |> Seq.map layout_of |> List.of_seq)
  | _ -> failwith "the parts of another type"

and element_layouts st given =
  Indices.bindings given
  |> List.map (fun (_, (({ ty; _ } : part), given)) -> layout st ty given)

let position_of { through; member; slot; body_id = _ } =
  let named (member, ({ ty; _ } : Ty.slot)) =
    { which = Named member; ty = Ty.drop_outer_restrict ty }
  in
  {
    path = List.map named (through @ [ (member, slot) ]);
    ty = Ty.drop_outer_restrict slot.ty;
  }

let second_value path =
  match List.rev path with
  | { which = Numbered _; _ } :: _ -> "giving an element a second value is"
  | { which = Named _; _ } :: _ | [] -> "giving a member a second value is"

let not_implemented_at st node what =
  report_at st (span node) (fun span -> Diagnostic.not_implemented span what);
  None

(* `(T)` where `T` names a type. The parser cannot tell it from a value. *)
let type_in_parens st e =
  match e with
  | Expr_paren parens ->
      (* Only a path can be a type here, and it is found first: what `((((x))))`
         names is under all of its parentheses. *)
      Expr_paren.as_type_or_expr parens
      |> Option.and_then (fun ty ->
          match named st e with
          | Some (_, Type_name) -> Some (parens, ty)
          | Some
              ( _,
                ( Local_or_global _ | Function_name _ | Constant_name _
                | Expression_name _ ) )
          | None ->
              None)
  | _ -> None

(* `T*(U)` where both are types. The parser reads it as a product, as nothing can
   be cast to the function type that it would be. *)
let is_function_type st = function
  | Expr_binary b -> (
      match (Expr_binary.op b, Expr_binary.lhs b, Expr_binary.rhs b) with
      | Some (Arithmetic Mul), Some result, Some params -> (
          match (named st result, type_in_parens st params) with
          | Some (_, Type_name), Some _ -> true
          | _, _ -> false)
      | _, _, _ -> false)
  | _ -> false

let postfix_base = function
  | Expr_call c -> Expr_call.callee c
  | Expr_index i -> Expr_index.base i
  | Expr_member f -> Expr_member.base f
  | Expr_slice s -> Expr_slice.base s
  | Expr_postfix p -> Expr_postfix.operand p
  | Expr_lit _ | Expr_path _ | Expr_paren _ | Expr_prefix _ | Expr_binary _
  | Expr_cond _ | Expr_sizeof _ | Expr_alignof _ | Expr_compound _ | Expr_cast _
  | Expr_macro _ | Expr_braced _ | Expr_error _ ->
      None

(* The first number in hexadecimal, `0x2`, if it is that of a power that someone
   can have meant: `2 ^ 31` and `10u ^ 3`. A number in hexadecimal is about bits,
   so `0x2 ^ 31` is not one of these. *)
let base_of_apparent_power (op : Operator.arith) lhs rhs =
  let without_suffix text =
    let is_digit = function '0' .. '9' -> true | _ -> false in
    String.to_seq text |> Seq.take_while is_digit |> String.of_seq
  in
  let integer = function
    | Expr_lit literal -> (
        match Expr_lit.tokens literal with
        | [ { kind = Int_const text; _ } ] -> Some (without_suffix text)
        | _ -> None)
    | _ -> None
  in
  match (op, integer lhs, integer rhs) with
  | Bit_xor, Some _, Some exponent when String.starts_with ~prefix:"0" exponent
    ->
      None
  | Bit_xor, Some "2", Some _ -> Some "0x2"
  | Bit_xor, Some "10", Some _ -> Some "0xa"
  | _ -> None

let is_cast_call st = function
  | Expr_call c ->
      Expr_call.callee c
      |> Option.and_then (type_in_parens st)
      |> Option.is_some
  | _ -> false

(* What C reads as a type or a cast in another way than the tree has it, and why
   that is rejected: `(T)-x` is a subtraction here, `(T)(x).y` a member of
   `(T)(x)`, and `(T*(U))x` a product and then an `x`. *)
let misread_type st e =
  match (type_in_parens st e, postfix_base e) with
  | Some _, _ -> Some (e, Errors.type_in_parens)
  | None, _ when is_function_type st e -> Some (e, Errors.function_type_as_value)
  | None, Some base when is_cast_call st base ->
      Some (base, Errors.cast_before_postfix)
  | None, _ -> None

type unconverted = As_required of Typed.expr | Number of Typed.expr

(* An expression where a type is required. The required type is passed down only
   where it can matter:

     Point p = b ? { 1, 2 } : q;    to each branch, as braces need it
     double d = b ? 1 : 2.5;        not to the branches of a number, which first
                                    convert to one type *)
let rec expr st ~expected e = expr_for st ~asked_by:Errors.Clam ~expected e

and expr_for st ~asked_by ~expected e =
  match unconverted_expr_for st ~asked_by ~expected e with
  | As_required value -> value
  | Number found -> converted_implicitly st e found expected

and unconverted_expr st ~expected e =
  unconverted_expr_for st ~asked_by:Errors.Clam ~expected e

and unconverted_expr_for st ~asked_by ~(expected : Ty.t) e =
  match e with
  | Expr_braced b -> As_required (braced st b ~expected)
  | Expr_paren _ when is_conditional e ->
      unconverted_expr_for st ~asked_by ~expected (without_parens e)
  (* The branches of one that is a number convert to one type first. *)
  | Expr_cond c when not (Ty.is_arithmetic expected) ->
      let condition, then_, else_ =
        each_branch st c
          ~check:
            (Option.fold
               ~none:(invalid (expr_span e))
               ~some:(expr_for st ~asked_by ~expected))
      in
      As_required
        (typed (expr_span e) (Conditional { condition; then_; else_ }) expected)
  | _ ->
      let found = infer st e in
      if converts_as_number found ~into:expected then Number found
      else As_required (require_for st e ~asked_by ~expected found)

(* One that is missing has been reported, and has the span of what it is missing
   from. *)
and expr_opt st ~within ~expected e =
  Option.fold ~none:(invalid within) ~some:(expr st ~expected) e

(* The value of a member, which must fit if that is a bit-field. *)
and expr_for_member st (member : Typed.member) ~expected ~at e =
  match member.range with
  | None -> expr st ~expected e
  | Some range when can_be_braced e -> in_range range (expr st ~expected e) ~at
  | Some range -> require_in_range st e ~expected range (infer st e) ~at

and assigned st ~within (place : Typed.place) ~expected ~at e =
  match (place, e) with
  | Member (_, member), Some e -> expr_for_member st member ~expected ~at e
  | (Variable _ | Deref _ | Element _), _ | _, None ->
      expr_opt st ~within ~expected e

(* An expression with nothing around it that requires a type. *)
and infer st e =
  match misread_type st e with
  | Some (at, diagnostic) -> reject st at diagnostic
  | None -> infer_as_read st e

and infer_as_read st e =
  match e with
  | Expr_lit l -> typed_literal st e l
  | Expr_path _ | Expr_member _ | Expr_index _ -> load e (locate st e)
  | Expr_paren p -> infer_opt st ~within:(node_span p) (Expr_paren.inner p)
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
      infer_opt st ~within:(node_span c) (Expr_cast.operand c)
      |> cast st e into ~at:(operator_span c)
  | Expr_macro m -> macro st e m
  | Expr_braced _ -> reject st e Errors.braced_unknown
  | Expr_slice s -> slice st s
  (* [Resolve] has reported these. *)
  | Expr_sizeof _ | Expr_alignof _ | Expr_error _ -> invalid (expr_span e)

and infer_opt st ~within e =
  Option.fold ~none:(invalid within) ~some:(infer st) e

and typed_literal st e l =
  match literal st l with
  | Boolean b -> typed (expr_span e) (Bool b) Bool
  | Number value -> number st e value
  | Null_pointer -> typed (expr_span e) Null Nullptr
  | Strings strings -> string st e strings

(* Places *)

and load e = function
  | In_place (place, slot) ->
      typed (expr_span e)
        (Load { place; slot })
        (Ty.drop_outer_restrict slot.ty)
  (* As in C, a function that is used as a value is a pointer to it. *)
  | Function_at value | Value value -> value

and locate st e =
  match misread_type st e with
  | Some (at, diagnostic) -> Value (reject st at diagnostic)
  | None -> locate_as_read st e

and locate_as_read st e =
  match e with
  | Expr_path _ ->
      let located = locate_name st e As_value in
      report_only_called st e located;
      located
  | Expr_paren p ->
      Expr_paren.inner p
      |> Option.fold ~none:(Value (invalid (node_span p))) ~some:(locate st)
  | Expr_prefix p when Expr_prefix.op p = Some Dereference ->
      let pointer =
        infer_opt st ~within:(node_span p) (Expr_prefix.operand p)
      in
      dereference st e pointer
  | Expr_member f -> locate_member st f
  | Expr_index i -> locate_element st i
  | _ -> Value (infer st e)

(* A name can be used in two ways that depend on what is known here:

   - A variable that may have no value is reported. It is then taken to have
     one, so that it is reported once and not at each use.
   - An optional that was found not to be null is a place that holds a `T*`, so
     `*p` is allowed after `if (p != nullptr)`. *)
and locate_name st e use =
  let found = named st e in
  Option.iter
    (fun (symbol, name) -> report_other_copy st e symbol name use)
    found;
  match found with
  | None -> Value (invalid (expr_span e))
  | Some (symbol, Local_or_global { ty; _ }) when Flow.is_unset st.flow symbol
    ->
      Flow.assign st.flow symbol;
      Value
        (reject st e (fun span -> Errors.unset span (Symbol.name symbol) ty))
  | Some (symbol, Local_or_global ({ ty = Optional ty; _ } as slot))
    when Flow.is_present st.flow symbol ->
      let present = Ty.mutable_ ty |> Ty.inside slot.access in
      In_place (Variable symbol, Ty.aligned slot.alignment present)
  | Some (symbol, Local_or_global slot) -> (
      match without_size st slot.ty with
      | Some diagnostic -> Value (reject st e diagnostic)
      | None -> In_place (Variable symbol, slot))
  | Some (symbol, Function_name signature) ->
      let ty = Ty.mutable_ (Function signature) in
      Function_at (typed (expr_span e) (Function symbol) (Ty.pointer_to ty))
  | Some (_, Constant_name constant) ->
      Value (literal_of (expr_span e) constant)
  | Some (symbol, Expression_name { slot; gives }) ->
      evaluated e symbol slot gives
  | Some (_, Type_name) -> Value (reject st e Errors.type_as_value)

(* A macro of a C header that is an expression. It is a call of a function that
   gives the value, as for `#define NEXT (counter + 1)`, or a pointer to the
   place, as for `errno`. *)
and evaluated e symbol slot gives =
  let signature = Interface.evaluating slot gives in
  let typed = typed (expr_span e) in
  let callee =
    typed (Function symbol) (Ty.pointer_to (Ty.mutable_ (Function signature)))
  in
  let result = typed (Call { callee; args = [] }) signature.result in
  match gives with
  | Place -> In_place (Deref result, slot)
  | Value -> Value result

and dereference st e (pointer : Typed.expr) =
  let rejected diagnostic = Value (reject st e diagnostic) in
  match pointer.ty with
  | Pointer { pointee = Function _; _ } -> Function_at pointer
  | Pointer to_ -> (
      let slot = Ty.pointee to_ in
      match without_size st slot.ty with
      | Some diagnostic -> rejected diagnostic
      | None -> In_place (Deref pointer, slot))
  | Optional _ as ty -> rejected (fun span -> Errors.optional_pointer span ty)
  | ( Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
    | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ ) as ty
    ->
      rejected (fun span -> Errors.not_a_pointer span ty)
  | Error -> Value (invalid (expr_span e))

(* `.` looks through any number of pointers. For a `Point** pp`, `pp.y` is the
   member `y` of `**pp`:

     Member (Deref (Load (Deref (Load (Variable pp)))), y) *)
and through_pointers st e located =
  match located with
  | In_place (_, { ty = Pointer _; _ }) | Value { ty = Pointer _; _ } ->
      through_pointers st e (dereference st e (load e located))
  | In_place _ | Function_at _ | Value _ -> located

and locate_member st f =
  match (Expr_member.base f, Expr_member.name f) with
  | Some base, Some token ->
      locate st base |> member_at st base token ~span:(node_span f)
  | _ -> Value (invalid (node_span f))

(* [span] is that of the member, with its base. *)
and member_at st base token located ~span =
  let located = through_pointers st base located in
  match located_ty located with
  | Slice slice ->
      let element = Ty.element slice in
      Value (slice_member st token (load base located) element ~span)
  | ty -> member_of st base token located ty ~span

and member_of st base token located ty ~span =
  match (member st base token ty, located) with
  | None, _ -> Value (invalid span)
  | Some _, Function_at _ -> failwith "a member of a function"
  | Some { through; member; slot; body_id = _ }, (In_place _ | Value _) ->
      List.fold ~init:located (step_into st ~span) (through @ [ (member, slot) ])

(* As in C, a member of what is `const` or `volatile` is so too. *)
and step_into st ~span located (member, (slot : Ty.slot)) =
  match located with
  | In_place (place, outer) ->
      In_place
        ( Member (place, member),
          Parts.member (layout_of_complete st) ~outer slot )
  | Value value ->
      Value
        (typed span
           (Member_of { value; member })
           (Ty.drop_outer_restrict slot.ty))
  | Function_at _ -> failwith "a member of a function"

and slice_member st (token : Token.t) slice element ~span =
  match Token.name token with
  | None -> invalid span
  | Some name -> (
      match slice_member_of name with
      | Some Length -> typed span (Length_of slice) (Integer Integer.size)
      | Some First -> typed span (Pointer_of slice) (Ty.pointer_to element)
      | None ->
          report st (Errors.no_slice_member token.span name);
          invalid span)

and locate_element st i =
  match Expr_index.base i with
  | None -> Value (invalid (node_span i))
  | Some written -> (
      let base = sequence st written ~otherwise:Errors.not_indexable in
      let index = index st ~within:(node_span i) (Expr_index.index i) in
      let at = operator_span i in
      match base with
      | Some (Sequence (base, element)) ->
          In_place (Element { base; index; at }, element)
      | Some (Array_alone (array, element)) ->
          Value (typed (node_span i) (Element_of { array; index; at }) element)
      | None -> Value (invalid (node_span i)))

(* What is indexed or sliced:

     int[3] xs in a place      Sequence, In_array: the length is known
     int[3] in no place        Array_alone, as in make().xs[0]
     int[] ys                  Sequence, In_slice: has its length with it
     int* p                    Sequence, At_pointer: no length, no check *)
and sequence st e ~otherwise =
  let rejected diagnostic =
    report_expr st e diagnostic;
    None
  in
  let located = locate st e in
  let ty = located_ty located in
  let elements element found : sequence option =
    match without_size st element with
    | Some diagnostic -> rejected diagnostic
    | None ->
        let base, element = found () in
        Some (Sequence (base, element))
  in
  match (ty, located) with
  | _, In_place (place, ({ ty = Array { element; length }; _ } as array)) ->
      let element = Parts.element (layout_of_complete st) ~array element in
      Some (Sequence (In_array { place; length }, element))
  | Array { element; _ }, Value array -> Some (Array_alone (array, element))
  | Array _, (In_place _ | Function_at _) ->
      failwith "an array that is another type"
  | Slice slice, _ ->
      elements slice.element (fun () ->
          (In_slice (load e located), Ty.element slice))
  | Pointer { pointee = Void; _ }, _ -> rejected Errors.no_elements_of_void
  | Pointer { pointee = Function _; _ }, _ ->
      rejected (fun span -> Errors.no_elements_of_function span ty)
  | Pointer pointer, _ ->
      elements pointer.pointee (fun () ->
          let element = Parts.element_behind (layout_of_complete st) pointer in
          (At_pointer (load e located), element))
  | Optional _, _ -> rejected (fun span -> Errors.optional_pointer span ty)
  | ( ( Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
      | Struct _ | Union _ | Enum_union _ | Abstract _ ),
      _ ) ->
      rejected (fun span -> otherwise span ty)
  | Error, _ -> None

(* As in C, an index can have any integer type. *)
and index st ~within e =
  let value : Typed.expr = infer_opt st ~within e in
  match (value.ty, e) with
  | (Integer _ | Error), _ | _, None -> value
  | Bool, Some e -> converted_at e value (Integer Integer.int)
  | ty, Some e -> reject st e (fun span -> Errors.not_an_integer span ty)

and slice st s =
  match Expr_slice.base s with
  | None -> invalid (node_span s)
  | Some written -> (
      let base = sequence st written ~otherwise:Errors.not_sliceable in
      let bound =
        Option.map (fun e -> index st ~within:(expr_span e) (Some e))
      in
      let low = bound (Expr_slice.low s) in
      let high = bound (Expr_slice.high s) in
      match base with
      | Some (Sequence (At_pointer { ty; _ }, _)) ->
          reject st written (fun span -> Errors.not_sliceable span ty)
      | Some (Sequence (In_array { place; _ }, element))
        when is_unaligned place element.ty ->
          reject st written Errors.address_of_unaligned
      | Some (Sequence (base, element)) ->
          typed (node_span s)
            (Part { base; low; high; at = operator_span s })
            (Ty.slice_of element)
      | Some (Array_alone _) -> reject st written Errors.slice_of_value
      | None -> invalid (node_span s))

(* The member that a token names in a value of type [ty], which [base] has. *)
and member st base (token : Token.t) (ty : Ty.t) =
  let rejected diagnostic =
    report_expr st base diagnostic;
    None
  in
  match (ty, Token.name token) with
  | (Struct id | Union id), Some name -> (
      match without_size st ty with
      | Some diagnostic -> rejected diagnostic
      | None ->
          let found = find_member st id name in
          note_member st token found;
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
  | Value { kind = Length_of _ | Pointer_of _; _ }, _ ->
      report_expr st e Errors.part_of_slice;
      None
  | Value _, Expr_compound _ ->
      report_expr st e (fun span ->
          Diagnostic.not_implemented span
            "changing or pointing to a compound literal is");
      None
  | (Function_at _ | Value _), _ ->
      report_expr st e otherwise;
      None

(* A variable alone is not read, so it need not have a value yet, and has its
   type as declared. *)
and target st e =
  let found =
    match named st e with
    | Some (symbol, (Local_or_global slot as name)) -> (
        report_other_copy st e symbol name As_value;
        match without_size st slot.ty with
        | Some diagnostic ->
            report_expr st e diagnostic;
            None
        | None -> Some (Typed.Variable symbol, slot))
    | Some (_, Function_name _) ->
        report_expr st e Errors.not_a_variable;
        None
    | Some (_, (Type_name | Constant_name _ | Expression_name _)) | None ->
        place st e ~otherwise:Errors.not_a_variable
  in
  match found with
  | Some (_, slot) when not (is_assignable st slot) ->
      report_expr st e (fun span -> Errors.assigned_const span slot);
      None
  | Some (place, slot) ->
      Some ({ Typed.place; slot }, Ty.drop_outer_restrict slot.ty)
  | None -> None

and address_of st operand ~span =
  match operand with
  | None -> invalid span
  | Some e -> (
      match locate st e with
      | Function_at pointer -> pointer
      | located -> (
          match place_of st e located ~otherwise:(no_address_of st e) with
          | Some (Member (_, { is_bit_field = true; _ }), _) ->
              reject st e Errors.address_of_bits
          | Some (place, { ty; _ }) when is_unaligned place ty ->
              reject st e Errors.address_of_unaligned
          | Some (place, slot) ->
              typed span (Address_of place) (Ty.pointer_to slot)
          | None -> invalid span))

(* Braced initializers *)

and compound st c =
  let ty = written_type st (Expr_compound.ty c) in
  Expr_compound.initializer_ c
  |> Option.fold ~none:(invalid (node_span c)) ~some:(braced st ~expected:ty)

and written_type st : operand option -> Ty.t = function
  | Some (Operand_type written) -> value_type st written
  | Some (Operand_type_or_expr operand) -> value_type_either st operand
  | Some (Operand_expr e) -> (reject st e Interface.not_a_type).ty
  | None -> Error

(* Constants *)

(* The cast that [e] is, which was checked before. *)
and cast_written (st : State.t) e : Constant_operands.cast option =
  let cast_to ~at operand : Constant_operands.cast =
    { into = type_of_cast st ~at; operand }
  in
  match e with
  | Expr_cast c ->
      Expr_cast.operand c |> Option.map (cast_to ~at:(operator_span c))
  | Expr_call c -> (
      match
        ( Expr_call.callee c |> Option.and_then (type_in_parens st),
          Expr_call.args c )
      with
      | Some (parens, _), [ operand ] ->
          Some (cast_to ~at:(operator_span parens) operand)
      | Some _, ([] | _ :: _ :: _) | None, _ -> None)
  | _ -> None

(* Nothing more is said about a [value] with a part that was reported. *)
and check_operands st e ~whole value =
  if Constexpr_body.has_invalid value then Ok ()
  else check_valid_operands st e ~whole

and check_valid_operands st e ~whole =
  let function_ symbol ~used_at : Constant_operands.name =
    match st.declarations.value symbol ~used_at with
    | Some { kind = Function { constexpr; _ }; _ } ->
        Function { name = Symbol.name symbol; constexpr }
    | Some { kind = Variable _ | Constant _ | Expression _; _ } | None ->
        failwith "a function that is not declared as one"
  in
  let named e : Constant_operands.name =
    match named st e with
    | Some (_, Constant_name constant) -> Constant constant
    | Some (_, (Local_or_global _ | Expression_name _)) -> Variable
    | Some (symbol, Function_name _) ->
        function_ symbol ~used_at:(expr_span (without_parens e))
    | Some (_, Type_name) | None -> Other
  in
  let has_value ({ into; operand } : Constant_operands.cast) =
    let literal, _ =
      Diagnostics.collecting st.diagnostics (fun () -> infer st operand)
    in
    Result.bind (Constant.eval literal) (Constant.convert into) |> Result.is_ok
  in
  Constant_operands.check { named; cast = cast_written st; has_value } ~whole e

and required_integer st e ~written_as value =
  let* constant = Constant.required ~call:st.call value in
  let* () = check_operands st e ~whole:written_as value in
  Ok constant

(* Conversions *)

(* A value is cast to `void` to be dropped. *)
and converted_to st : operand -> Ty.t = function
  | Operand_type written -> result_type st written
  | (Operand_type_or_expr _ | Operand_expr _) as operand ->
      written_type st (Some operand)

and macro st e m =
  match (Macro.conversion m, Expr_macro.arguments m) with
  (* [Resolve] has reported it. *)
  | None, _ -> invalid (expr_span e)
  | Some conversion, Arguments [ ty; value ] -> (
      let ty = converted_to st ty in
      match value with
      | Operand_expr value -> convert st e m conversion ty value
      | Operand_type_or_expr value ->
          Type_or_expr.as_expr value
          |> Option.fold
               ~none:(invalid (expr_span e))
               ~some:(convert st e m conversion ty)
      | Operand_type _ -> reject st e Errors.type_as_value)
  | Some conversion, (No_arguments | String_argument _ | Arguments _) ->
      reject st e (fun span ->
          Errors.conversion_arguments span (Macro.text conversion))

and convert st e m (conversion : Macro.conversion) (into : Ty.t) operand =
  let value = infer st operand in
  match conversion with To_enum -> to_enum st e into value ~at:(macro_span m)

(* Of a constant, what the check finds is known already. *)
and to_enum st e into (value : Typed.expr) ~at =
  match (value.ty, into) with
  | Error, _ | _, Error -> invalid (expr_span e)
  | Integer _, Enum enum -> (
      let enumerators = enumerators st enum in
      let converted =
        typed (expr_span e) (To_enum { value; enumerators; at }) into
      in
      match Constant.eval converted with
      | Error (Undefined No_enumerator) ->
          reject st e (fun span -> Errors.no_such_enumerator span into)
      | Ok _ | Error _ -> converted)
  | from, Enum _ -> reject st e (fun span -> Errors.not_from_integer span ~from)
  | _, _ -> reject st e (fun span -> Errors.not_to_enum span into)

and cast st e into (value : Typed.expr) ~at =
  note_cast st ~at into;
  let from = value.ty in
  match (from, into) with
  | Error, _ | _, Error -> invalid (expr_span e)
  | _ when Ty.agrees from into -> value
  | (Integer _ | Floating _ | Bool | Enum _), (Integer _ | Floating _ | Bool)
  | (Pointer _ | Optional _), (Integer _ | Bool)
  | Nullptr, Bool
  | Integer _, Optional _ ->
      converted value into ~at ~span:(expr_span e)
  | _, Void -> typed (expr_span e) (Convert { value; at }) into
  | _ when Ty.coerces ~from:(source st value) ~into -> coerce st e value ~into
  | (Optional _ | Nullptr | Integer _), Pointer _ ->
      reject st e (fun span -> Errors.casts_away_null span ~from ~into)
  | (Pointer _ | Optional _), (Pointer _ | Optional _)
    when Ty.forgets_null ~from ~into ->
      reject st e (fun span -> Errors.casts_away_inner_null span ~from ~into)
  | (Pointer _ | Optional _), (Pointer _ | Optional _)
    when Ty.points_to_function from = Ty.points_to_function into ->
      Ty.first_dropped_restrict ~from ~into
      |> Option.iter (fun position ->
          report st
            (Errors.cast_drops_restrict (expr_span e) ~from ~into ~position));
      typed (expr_span e) (Coerce value) into
  | _ ->
      reject st e (fun span ->
          Errors.no_conversion span ~from:(source st value) ~into)

and braced st b ~(expected : Ty.t) =
  match (expected, span b) with
  | (Struct _ | Union _ | Array _), Some span
    when List.is_empty (Expr_braced.items b) && has_zero st expected ->
      typed span Zeroes expected
  | (Struct _ | Union _ | Array _), Some span -> braced_whole st b span expected
  | Enum_union id, Some span -> braced_case st b span id
  | Slice { element; _ }, Some span -> (
      match without_size st element with
      | Some diagnostic ->
          values_alone st (Expr_braced.items b);
          report st (diagnostic span);
          invalid span
      | None -> braced_slice st b span expected (Ty.drop_outer_restrict element)
      )
  | Abstract _, Some span ->
      values_alone st (Expr_braced.items b);
      report st (Errors.braced_abstract span expected);
      invalid span
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ ),
      Some span ) ->
      values_alone st (Expr_braced.items b);
      report st (Errors.braced_scalar span expected);
      invalid span
  | Error, _ | _, None ->
      values_alone st (Expr_braced.items b);
      invalid (node_span b)

and braced_whole st b span ty =
  let ({ given; values; _ } as filled) = filled st b ty in
  match missing_in st ty given ~within:[] with
  | [] ->
      typed span
        (Members { values = List.rev values; layout = layout st ty given })
        ty
  | missing -> without_all st b span ty filled missing

(* A slice of an array that the braces make. It is checked as an array with no
   limit. Its length is known once the items are: the largest index and one.

     int[] xs = { [2] = 30, [0] = 10, 20 };      length 3: 10, 20, 30 *)
and braced_slice st b span ty element =
  let ({ given; values; _ } as filled) =
    filled st b ~shown:ty (Array { element; length = max_int })
  in
  match given with
  | Whole _ -> failwith "a slice with one value"
  | Parts elements -> (
      let length =
        Indices.max_binding_opt elements
        |> Option.fold ~none:0 ~some:(fun (index, _) -> index + 1)
      in
      match missing_elements st elements ~length ~within:[] with
      | [] ->
          let values = List.rev values in
          let elements = Iarray.of_list (element_layouts st elements) in
          typed span (Slice_literal { values; elements }) ty
      | missing -> without_all st b span ty filled missing)

(* What was reported may have been for what is missing. *)
and without_all st b span ty { is_reported; count; _ } missing =
  let items = Expr_braced.items b in
  let is_empty = List.is_empty items in
  let is_designated item = not (List.is_empty (Init_item.designators item)) in
  if not is_reported then
    report st
      (match ty with
      | Union id when is_empty ->
          Errors.no_member_given span ty ~without_zero:(without_zero st id)
      | Struct id | Union id ->
          Errors.missing_members span ty missing ~is_empty
            ~without_zero:(without_zero st id)
      | Array { element; length } ->
          let has_zero = has_zero st element in
          if List.exists is_designated items then
            Errors.missing_elements span ty missing ~has_zero
          else Errors.too_few_elements span ty ~given:count ~length ~has_zero
      | _ -> Errors.missing_elements span ty missing ~has_zero:false);
  invalid span

(* Give each item its place, in the order written. [shown] is the type that a
   message has. *)
and filled ?shown st b ty =
  let shown = Option.value shown ~default:ty in
  let start =
    {
      given = Parts Indices.empty;
      values = [];
      count = 0;
      rest = Known (parts st ty |> Seq.map alone);
      is_reported = false;
    }
  in
  Expr_braced.items b
  |> List.fold ~init:start (fun filled item ->
      initialized st ty item filled ~shown
      |> Option.value
           ~default:{ filled with rest = Unknown; is_reported = true })

(* The values of a braced initializer whose types are not known. *)
and values_alone st items =
  List.iter
    (fun item ->
      ignore
        (expr_opt st ~within:(node_span item) ~expected:Error
           (Init_item.value item)))
    items

(* One designated case, which the enum union then holds. *)
and braced_case st b span id =
  let ty : Ty.t = Enum_union id in
  let rejected diagnostic =
    values_alone st (Expr_braced.items b);
    report st diagnostic;
    invalid span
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
    invalid span
  in
  match Init_item.designators item with
  | [ designator ] -> (
      match designated_case_name st ty id designator with
      | Some { member; slot; _ } ->
          case_of st item ty member (Ty.drop_outer_restrict slot.ty) ~span
      | None -> rejected ())
  | [] ->
      report st (Errors.case_not_named span ty);
      rejected ()
  | _ :: _ :: _ ->
      report_at st (Ast.span item) (fun span ->
          Errors.designator_inside span ty);
      rejected ()

and designated_case_name st ty id designator =
  match Designator.designation designator with
  | Some (Designate_member token) -> designated_member st ty id token
  | Some (Designate_index _) ->
      report_at st (span designator) (fun span ->
          Errors.no_designated_element span ty);
      None
  | None -> None

and case_of st item ty case (payload : Ty.t) ~span =
  match (payload, Init_item.value item) with
  | Void, Some (Expr_braced inner) when List.is_empty (Expr_braced.items inner)
    ->
      typed span (Case_of { case; payload = None }) ty
  | Void, Some e ->
      (match e with
      | Expr_braced inner -> values_alone st (Expr_braced.items inner)
      | _ -> ignore (infer st e));
      reject st e (Errors.payload_of_void case)
  | _, _ ->
      member_value st item payload
      |> Option.fold ~none:(invalid span) ~some:(fun payload ->
          typed span (Case_of { case; payload = Some payload }) ty)

(* With the value of an item added. [None] when the item was reported, after
   which the part that comes next is not known. *)
and initialized st ty item ({ given; values; count; rest; _ } as filled) ~shown
    =
  let position =
    match Init_item.designators item with
    | [] ->
        let position = positional st item filled ~shown in
        Option.iter (fun { path; _ } -> fill_by_place st ty item path) position;
        position
    | first :: inside ->
        Option.bind
          (designated st ty first ~shown)
          (designated_inside st inside)
  in
  let rejected () =
    ignore
      (expr_opt st ~within:(node_span item) ~expected:Error
         (Init_item.value item));
    None
  in
  match position with
  | None -> rejected ()
  | Some position -> (
      match add ty position.path count (Some given) with
      | Ok given ->
          part_value st item position
          |> Option.map (fun value ->
              {
                filled with
                given;
                values = value :: values;
                count = count + 1;
                rest = Known (left_after st ty position.path ~rest);
              })
      | Error Same_part ->
          ignore (rejected ());
          not_implemented_at st item (second_value position.path)
      | Error (Same_union union) ->
          report_at st (span item) (fun span ->
              Errors.several_members span union);
          rejected ())

and part_value st item { path; ty } =
  match (List.rev path, Init_item.value item, span item) with
  | { which = Named ({ range = Some _; _ } as member); _ } :: _, Some e, Some at
    ->
      Some (expr_for_member st member ~expected:ty ~at e)
  | _ -> member_value st item ty

(* The value of an item for a member or an element of type [ty]. C lets the
   braces of one that is a struct or an array be left out:

     Line a = { { 1, 2 }, { 3, 4 } };
     Line b = { 1, 2, 3, 4 };              the same in C, not implemented here

   In `b` the first item is an `int` for `from`, a `Point`. So the type of the
   item is found first, and a number or a pointer there means that braces were left
   out. *)
and member_value st item (ty : Ty.t) =
  match (ty, Init_item.value item) with
  | _, None -> Some (invalid (node_span item))
  | _, Some e when can_be_braced e -> Some (expr st ~expected:ty e)
  | (Function _ | Struct _ | Union _ | Enum_union _ | Array _), Some e -> (
      let found = infer st e in
      match found.ty with
      | Struct _ | Union _ | Enum_union _ | Array _ | Slice _ | Error ->
          Some (require st e ~expected:ty found)
      | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Abstract _ ->
          not_implemented_at st item "leaving out inner braces is")
  | _, Some e -> Some (expr st ~expected:ty e)

(* As in C, a value with no designator is for the part after the last one. *)
and positional st item { rest; given; _ } ~shown =
  match rest with
  | Unknown -> None
  | Known rest -> (
      match (Seq.uncons rest, shown, given) with
      | Some (next, _), _, _ -> Some next
      | None, Ty.Union _, Parts given when not (Indices.is_empty given) ->
          report_at st (span item) (fun span ->
              Errors.several_members span shown);
          None
      | None, Array _, _ ->
          report_at st (span item) (fun span ->
              Errors.too_many_elements span shown);
          None
      | None, _, _ ->
          report_at st (span item) (fun span ->
              Errors.too_many_members span shown);
          None)

(* Where the rest of the designators lead from a position. *)
and designated_inside st designators position =
  match designators with
  | [] -> Some position
  | next :: inside ->
      Option.bind (designated st position.ty next ~shown:position.ty)
        (fun { path; ty } ->
          designated_inside st inside { path = position.path @ path; ty })

(* The part of a [ty] that a designator names. *)
and designated st (ty : Ty.t) designator ~shown =
  match (ty, Designator.designation designator) with
  | _, None | Error, _ -> None
  | (Enum_union _ | Slice _), Some _ ->
      report_at st (span designator) (fun span ->
          Errors.designator_inside span ty);
      None
  | (Struct id | Union id), Some (Designate_member token) ->
      designated_member st ty id token |> Option.map position_of
  | Array { element; length }, Some (Designate_index e) ->
      designated_index st e ~length ~shown
      |> Option.map (fun index ->
          alone { which = Numbered index; ty = element })
  | _, Some (Designate_member _) ->
      report_at st (span designator) (fun span ->
          Errors.no_designated_member span shown);
      None
  | _, Some (Designate_index _) ->
      report_at st (span designator) (fun span ->
          Errors.no_designated_element span shown);
      None

and designated_member st ty id (token : Token.t) =
  let name = Token.name token in
  let found = Option.bind name (find_member st id) in
  note_member st token found;
  (match (name, found) with
  | Some name, None ->
      report st
        (match ty with
        | Ty.Enum_union _ -> Errors.no_case token.span name ty
        | _ -> Errors.no_member token.span ~name ty)
  | Some _, Some _ | None, _ -> ());
  found

and designated_index st e ~length ~shown =
  let value = index st ~within:(expr_span e) (Some e) in
  let position =
    let* position =
      Constant.required_position ~call:st.call value ~at_most:(length - 1)
    in
    let* () = check_operands st e ~whole:value.ty value in
    Ok position
  in
  match (value.ty, position) with
  | Error, _ -> None
  | _, Ok index -> Some index
  | _, Error (Undefined Out_of_bounds) ->
      report_expr st e (fun span -> Errors.index_out_of_bounds span shown);
      None
  | _, Error error ->
      Errors.index_not_constant (expr_span e) error |> Option.iter (report st);
      None

(* Something used as true or false. Where control goes on from is one of the
   outcomes. *)
and condition st ~within e : Typed.expr * outcomes =
  match Option.map without_parens e with
  | Some (Expr_prefix p) when Expr_prefix.op p = Some Not ->
      let span = node_span p in
      let operand, { holds; fails } =
        condition st ~within:span (Expr_prefix.operand p)
      in
      (typed span (Not operand) Bool, { holds = fails; fails = holds })
  | Some (Expr_binary b) when Expr_binary.op b = Some Logical_and ->
      let span = node_span b in
      let lhs, first = condition st ~within:span (Expr_binary.lhs b) in
      Flow.go_on st.flow first.holds;
      let rhs, second = condition st ~within:span (Expr_binary.rhs b) in
      let fails = Flow.either first.fails second.fails in
      (typed span (Logical_and (lhs, rhs)) Bool, { second with fails })
  | Some (Expr_binary b) when Expr_binary.op b = Some Logical_or ->
      let span = node_span b in
      let lhs, first = condition st ~within:span (Expr_binary.lhs b) in
      Flow.go_on st.flow first.fails;
      let rhs, second = condition st ~within:span (Expr_binary.rhs b) in
      let holds = Flow.either first.holds second.holds in
      (typed span (Logical_or (lhs, rhs)) Bool, { second with holds })
  | Some _ | None ->
      let condition = simple_condition st ~within e in
      (condition, simple_outcomes st condition)

and simple_condition st ~within e =
  let value : Typed.expr = truth_in (infer_non_void st ~within e) in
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

(* A condition whose value is what is wanted, as in `bool b = p && q;`. Control
   goes on from both outcomes, so nothing is learned from it. *)
and truth_value st e =
  let value, outcomes = condition st ~within:(expr_span e) (Some e) in
  Flow.go_on st.flow (Flow.either outcomes.holds outcomes.fails);
  value

(* The condition and the branches of a `?:`, each branch checked with what the
   condition says. *)
and each_branch st c ~check =
  let condition, { holds; fails } =
    condition st ~within:(node_span c) (Expr_cond.condition c)
  in
  let then_, else_ =
    Flow.branch st.flow
      (holds, fun () -> check (Expr_cond.then_ c))
      (fails, fun () -> check (Expr_cond.else_ c))
  in
  (condition, then_, else_)

(* What a `switch` is on, which can be in a place. *)
and selection st ~within = function
  | None -> (invalid within, None)
  | Some e -> (
      match locate st e with
      | In_place (_, slot) as located -> (load e located, Some slot)
      | (Function_at _ | Value _) as located -> (load e located, None))

and infer_non_void st ~within e =
  let value : Typed.expr = infer_opt st ~within e in
  match (value.ty, e) with
  | Void, Some e -> reject st e Errors.not_a_value
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ | Error ),
      _ ) ->
      value

and prefix_arithmetic st e p op =
  let at = operator_span p in
  let value =
    promote (infer_opt st ~within:(node_span p) (Expr_prefix.operand p)) ~at
  in
  match op with
  | `Bit_not ->
      arithmetic st e ~on:(Integers { operator = "~" }) (Bit_not value) value.ty
      |> folded value
  | `Negate ->
      arithmetic st e ~on:Numbers (Negate { operand = value; at }) value.ty
      |> folded value
  | `Plus -> arithmetic st e ~on:Numbers value.kind value.ty

and prefix st e p =
  let step direction value =
    step st e (Expr_prefix.operand p) ~at:(operator_span p) direction value
  in
  match Expr_prefix.op p with
  | Some Plus -> prefix_arithmetic st e p `Plus
  | Some Negate -> prefix_arithmetic st e p `Negate
  | Some Bit_not -> prefix_arithmetic st e p `Bit_not
  | Some Not -> truth_value st e |> int_of_truth e
  | Some Pre_increment -> step Typed.Up Typed.After
  | Some Pre_decrement -> step Typed.Down Typed.After
  | Some Address_of -> address_of st (Expr_prefix.operand p) ~span:(node_span p)
  | Some Dereference -> load e (locate st e)
  | None -> invalid (node_span p)

and postfix st e p =
  let step direction value =
    step st e (Expr_postfix.operand p) ~at:(operator_span p) direction value
  in
  match Expr_postfix.op p with
  | Some Post_increment -> step Typed.Up Typed.Before
  | Some Post_decrement -> step Typed.Down Typed.Before
  | Some Assert_present ->
      let operand = Expr_postfix.operand p in
      infer_opt st ~within:(node_span p) operand
      |> assert_present st e ~written:operand ~at:(operator_span p)
  | None -> invalid (node_span p)

and assert_present st e ~written ~at (value : Typed.expr) =
  match value.ty with
  | Optional ty ->
      typed (expr_span e) (Assert_present { pointer = value; at }) ty
  | Pointer _ ->
      report_written st written Errors.unused_assertion;
      value
  | Error -> invalid (expr_span e)
  | ( Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
    | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ ) as ty
    ->
      reject st e (fun span -> Errors.not_optional span ~operator:"!" ty)

(* The place of something read and then assigned to. *)
and target_to_update st e =
  match (target st e, Uses.named st.resolved e) with
  | Some _, Some symbol when Flow.is_unset st.flow symbol ->
      ignore (locate st e);
      None
  | target, _ -> target

and step st e operand ~at direction value =
  let span = expr_span e in
  match operand with
  | None -> invalid span
  | Some operand -> (
      match target_to_update st operand with
      | None -> invalid span
      | Some (target, ty) ->
          let kind = Typed.Step { target; direction; value; at } in
          { (arithmetic st operand ~on:Numbers kind ty) with span })

and binary st e b =
  let lhs = Expr_binary.lhs b and rhs = Expr_binary.rhs b in
  let span = node_span b in
  match Expr_binary.op b with
  | None -> invalid span
  | Some (Logical_and | Logical_or) -> truth_value st e |> int_of_truth e
  | Some Null_coalesce ->
      null_coalesce st e (infer_opt st ~within:span lhs) ~written:lhs rhs
  | Some (Arithmetic op) ->
      binary_arithmetic st e op lhs rhs ~at:(operator_span b)
  | Some (Comparison op) ->
      comparison st e op lhs rhs ~at:(operator_span b) |> int_of_truth e

and binary_arithmetic st e op lhs rhs ~at =
  let span = expr_span e in
  let left = infer_opt st ~within:span lhs in
  let right = infer_opt st ~within:span rhs in
  match (lhs, rhs) with
  | _ when is_pointer left.ty || is_pointer right.ty -> pointer_arithmetic st e
  | Some lhs, Some rhs ->
      base_of_apparent_power op lhs rhs
      |> Option.iter (fun in_hexadecimal ->
          report_expr st e (Errors.like_a_power ~in_hexadecimal));
      operation st op ~at
        { written = lhs; value = left }
        { written = rhs; value = right }
      |> Option.fold ~none:(invalid span)
           ~some:(fun { lhs; rhs; computed_in } ->
             typed span (Arith { op; lhs; rhs; at }) computed_in)
  | None, _ | _, None -> invalid span

(* `value ?? rhs`, where [rhs] is evaluated only when [value] is null. For an
   `int*? p`:

     p ?? q       int*  if q is an int*: the result is never null
     p ?? r       int*? if r is an int*? *)
and null_coalesce st e (value : Typed.expr) ~written:lhs rhs =
  let span = expr_span e in
  let present = Flow.here st.flow in
  let default = infer_opt st ~within:span rhs in
  Flow.go_on st.flow (Flow.either present (Flow.here st.flow));
  let gives ty written ~expected =
    let default = require st written ~expected default in
    match default.ty with
    | Error -> invalid span
    | _ -> typed span (Null_coalesce { value; default }) ty
  in
  match (value.ty, rhs) with
  | Error, _ | _, None -> invalid span
  | (Optional present as optional), Some written ->
      let gives_present =
        Ty.agrees present default.ty
        || Ty.coerces ~from:(source st default) ~into:present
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
  let span = expr_span e in
  let left = infer_opt st ~within:span lhs in
  let right = infer_opt st ~within:span rhs in
  let left, right =
    match (op, left.ty, right.ty) with
    | (Eq | Ne), Pointer _, Nullptr -> (never_null st op lhs left, right)
    | (Eq | Ne), Nullptr, Pointer _ -> (left, never_null st op rhs right)
    | _ -> (left, right)
  in
  let lhs, rhs, (ty : Ty.t) = common_type st e ~operator left right ~at in
  let compared () = typed span (Compare { op; lhs; rhs }) Bool in
  match ty with
  | Integer _ | Floating _ | Bool | Enum _ -> compared ()
  | Pointer _ | Optional _ | Nullptr -> (
      match op with
      | Eq | Ne -> compared ()
      | (Lt | Gt | Le | Ge) when Ty.points_to_function ty ->
          reject st e (fun span -> Errors.functions_in_order span ~operator)
      | Lt | Gt | Le | Ge ->
          reject st e (fun span ->
              Diagnostic.not_implemented span "the order of pointers is"))
  | Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
  | Slice _ ->
      reject st e (fun span -> Errors.not_comparable span ~operator ty)
  | Void -> reject st e Errors.not_a_value
  | Error -> typed span Invalid Bool

(* A `T*` that is compared to `nullptr` is compared as a `T*?`. *)
and never_null st op written (value : Typed.expr) =
  report_written st written
    (Errors.known_comparison
       ~holds:
         (match op with Operator.Ne -> true | Eq | Lt | Gt | Le | Ge -> false));
  written
  |> Option.fold ~none:value ~some:(fun e ->
      coerce st e value ~into:(Optional value.ty))

(* Both operands in one type. Numbers convert as for arithmetic. Of others, one
   operand coerces to the type of the other, as C has it for pointers: in
   `maybe == p`, for an `int*?` and an `int*`, `p` becomes an `int*?`. *)
and common_type st e ~operator (lhs : Typed.expr) (rhs : Typed.expr) ~at =
  match (lhs.ty, rhs.ty) with
  | Error, _ | _, Error -> (lhs, rhs, Ty.Error)
  | a, b when Ty.is_arithmetic a && Ty.is_arithmetic b ->
      usual_conversions lhs rhs ~at
  | a, b when Ty.agrees a b -> (lhs, rhs, a)
  | _, b when Ty.coerces ~from:(source st lhs) ~into:b ->
      (coerce st e lhs ~into:b, rhs, b)
  | a, _ when Ty.coerces ~from:(source st rhs) ~into:a ->
      (lhs, coerce st e rhs ~into:a, a)
  | _ ->
      report_expr st e (fun span ->
          Errors.operands_differ span ~operator ~lhs:(source st lhs)
            ~rhs:(source st rhs)
            ~has_null_constant:
              (Constant.is_null_constant lhs || Constant.is_null_constant rhs));
      (lhs, rhs, Error)

and conditional st e c =
  let span = node_span c in
  let condition, then_, else_ =
    each_branch st c ~check:(infer_opt st ~within:span)
  in
  let then_, else_, ty =
    match (then_.ty, else_.ty) with
    | (Pointer _ as pointer), Nullptr | Nullptr, (Pointer _ as pointer) ->
        let ty = Ty.Optional pointer in
        ( typed then_.span (Coerce then_) ty,
          typed else_.span (Coerce else_) ty,
          ty )
    | _ -> common_type st e ~operator:"?:" then_ else_ ~at:(operator_span c)
  in
  typed span (Conditional { condition; then_; else_ }) ty

(* `(T)(x)` is a cast if `T` is a type. *)
and call st c =
  match Expr_call.callee c |> Option.and_then (type_in_parens st) with
  | Some (parens, ty) ->
      cast_call st c
        (converted_to st (Operand_type_or_expr ty))
        ~at:(operator_span parens)
  | None -> call_value st c

and cast_call st c into ~at =
  match Expr_call.args c with
  | [ operand ] -> infer st operand |> cast st (Expr_call c) into ~at
  | [] | _ :: _ :: _ ->
      arguments_alone st c;
      reject st (Expr_call c) Errors.cast_operands

and call_value st c =
  match Option.map without_parens (Expr_call.callee c) with
  | None -> invalid (node_span c)
  | Some written -> (
      let callee = called st written |> load written in
      let rejected diagnostic =
        arguments_alone st c;
        reject st written diagnostic
      in
      match callee.ty with
      | Pointer { pointee = Function signature; _ } ->
          call_sized st c written callee signature
      | Optional (Pointer { pointee = Function _; _ }) as ty ->
          rejected (fun span -> Errors.optional_function span ty)
      | Error | Pointer { pointee = Error; _ } ->
          arguments_alone st c;
          invalid (node_span c)
      | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
      | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
      | Array _ | Slice _ ->
          rejected (fun span -> Errors.not_a_function span callee.ty))

(* [x.f(a)] calls the member [f] if there is one. *)
and called st written =
  match misread_type st written with
  | Some (at, diagnostic) -> Value (reject st at diagnostic)
  | None -> called_as_read st written

and called_as_read st written =
  match written with
  | Expr_member f -> (
      match (Expr_member.base f, Expr_member.name f) with
      | Some base, Some token ->
          let located = locate st base in
          if is_method st token (located_ty located) then
            Value
              (reject st written (fun span ->
                   Diagnostic.not_implemented span "method calls are"))
          else member_at st base token located ~span:(node_span f)
      | _ -> Value (invalid (node_span f)))
  | Expr_path _ -> locate_name st written Called
  | _ -> locate st written

(* The arguments of a call whose function is not known. *)
and arguments_alone st c =
  Expr_call.args c |> List.iter (fun e -> ignore (expr st ~expected:Error e))

(* What is passed and returned by value must have a size. *)
and call_sized st c written callee signature =
  match
    List.find_map (without_size st)
      (signature.result :: Iarray.to_list signature.params)
  with
  | Some diagnostic ->
      arguments_alone st c;
      reject st written diagnostic
  | None -> call_function st c callee signature

(* The arguments after the last parameter are for the `...`. *)
and arguments st params args ~asked_by =
  let argument index e =
    if index < Iarray.length params then
      expr_for st ~asked_by
        ~expected:(Ty.drop_outer_restrict (Iarray.get params index))
        e
    else variable_argument st e
  in
  Iarray.mapi argument args |> Iarray.to_list

and variable_argument st e =
  let found = infer_non_void st ~within:(expr_span e) (Some e) in
  match found.ty with
  | (Struct _ | Union _) as ty when has_size_zero st ty ->
      reject st e (Size_errors.zero_for_dots Ty.pp ty)
  | Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Error ->
      found
  | (Array _ | Slice _ | Abstract _ | Void) as ty ->
      reject st e (fun span -> Errors.not_for_c span ty)

and call_function st c callee signature =
  let args = Iarray.of_list (Expr_call.args c) in
  if Ty.has_unknown_params signature then (
    arguments_alone st c;
    typed (node_span c) Invalid signature.result)
  else if not (takes signature args) then (
    arguments_alone st c;
    report_at st (span c) (fun span ->
        Errors.argument_count span ~signature ~found:(Iarray.length args));
    typed (node_span c) Invalid signature.result)
  else
    let asked_by = declared_by st callee in
    let args = arguments st signature.params args ~asked_by in
    if never_returns st callee then Flow.stop st.flow;
    typed (node_span c) (Call { callee; args }) signature.result

(* The call that is all of [e], without what converts its result. *)
let rec call_that_is e (value : Typed.expr) =
  match value.kind with
  | Call { callee; _ } when Source.Span.equal value.span (expr_span e) ->
      Some (callee, value.ty)
  | Convert { value; _ } | Coerce value -> call_that_is e value
  | _ -> None

let rec without_conversions (value : Typed.expr) =
  match value.kind with
  | Convert { value; _ } | Coerce value -> without_conversions value
  | _ -> value

let warn_of_unused_result st e callee ty =
  match named_callee st callee with
  | Some (symbol, { nodiscard = Some mark; _ }) ->
      report_expr st e (fun span ->
          Errors.unused_result_of_function span (Symbol.name symbol) mark)
  | Some (_, { nodiscard = None; _ }) | None ->
      Interface.Nodiscard_types.find ty
        (Interface.Elaborate.nodiscard (State.bodies st))
      |> Option.iter (fun mark ->
          report_expr st e (fun span ->
              Errors.unused_result_of_type span ty mark))

(* Nothing uses the result of a call that is a whole statement, or a part of one
   that only hands it on: what a cast converts, or a branch of a `?:`. A cast to
   `void` says that this is meant. *)
let rec warn_of_ignored st e (value : Typed.expr) =
  match (without_parens e, cast_written st (without_parens e)) with
  | _, Some { into = Void; _ } -> ()
  | _, Some { operand; _ } -> warn_of_ignored st operand value
  | (Expr_call _ as call), None ->
      call_that_is call value
      |> Option.iter (fun (callee, ty) ->
          warn_of_unused_result st call callee ty)
  | Expr_cond c, None -> (
      match (without_conversions value).kind with
      | Conditional { then_; else_; condition = _ } ->
          warn_of_ignored_branch st (Expr_cond.then_ c) then_;
          warn_of_ignored_branch st (Expr_cond.else_ c) else_
      | _ -> ())
  | _, None -> ()

and warn_of_ignored_branch st branch value =
  Option.iter (fun e -> warn_of_ignored st e value) branch

let ignored st e =
  let value = infer st e in
  warn_of_ignored st e value;
  value
