open Ast
module Diagnostic = Source.Diagnostic
module Diagnostics = Source.Diagnostics
module Body_id = Symbol.Body_id
module Offsets = Source.Offset.Map

type constant_purpose = Length | Index | Enumerator | Width

type declared =
  | Being_read of {
      token : Token.t;
      value : unit -> Integer.typed_value option;
    }
  | Read of { token : Token.t; enum : Ty.enum; value : Z.t }

type evaluated = {
  found : Integer.typed_value option;
  diagnostics : Diagnostic.t list;
}

type constant = constant_purpose -> expr -> evaluated

type body_kind =
  | Struct_body
  | Union_body
  | Enum_union_body of { tag : Integer.t }

type array = { whole : Ty.t; element : Ty.t; origin : array_origin }

and array_origin =
  | Written of Source.Span.t  (** where its length is *)
  | Made of { from : Ty.t; used_at : Source.Span.t }
      (** by an instance, from the array [from] *)

type checked_in = This_file | Another_file
type made_array = { made : Ty.t; from : Ty.t; used_at : Source.Span.t }

type declared_member = {
  member : Ty.member;
  span : Source.Span.t;
  name_span : Source.Span.t option;
  deprecated : Attributes.mark option;
      (** the `x` of `int x;`, and [None] for a member with no name or one of an
          instance, which is not written there *)
}

(** How far one declaration in the body of a struct is, as `int x, y;`. *)
type item_progress =
  | Not_read
  | Item_being_read
  | Item_read of declared_member list

type item = {
  declaration : member_item;
  item_span : Source.Span.t;
  mutable item_progress : item_progress;
}

type t = {
  target : Target.t;
  module_id : Symbol.Module_id.t;
  place : Body_id.place;
  owner : Symbol.Owner.t;
  name : t -> path -> Ty.slot;
  tag : t -> ty_tag -> path -> Ty.slot;
  constant : constant;
  declare : declared -> unit;
  store : store;
  diagnostics : Diagnostics.t;
}

and store = {
  mutable met : Body_id.t list;
      (** the bodies that {!finish} has to read, the last one first *)
  mutable left_to_others : Body_id.Set.t;
      (** the instances that only [Another_file] has asked for so far *)
  mutable arrays : array list;
      (** whose size is not checked yet, as an element can be waiting *)
  mutable reported : made_array list;
      (** those of instances that were too large *)
  bodies : bodies;
  mutable member_declarations : Named.name list;
      (** the name of each member of a body that was written here, the last one
          first *)
}
(** What is left to do for the bodies that were met, whatever names are in scope
    where they are written. *)

and bodies = {
  structs : Ty.structs ref;
  mutable enums : Ty.enums;
  mutable nodiscard : Nodiscard_types.t;
  mutable deprecated_members : Deprecated_members.t;
  progress : (waiting, members_read) Body_progress.t;
  mutable with_reported_part : Body_id.Set.t;
      (** those with a member that was reported, or that are too large *)
  layout_of : Ty.t -> Layout.t;  (** of a type whose bodies are known *)
  is_assignable : Ty.slot -> bool;
  has_zero : Ty.t -> bool;
  has_size_zero : Ty.t -> bool;
  mutable arrays_left : array list;
      (** those in functions, of elements that were not known when the function
          was checked *)
}

(** What the members of a body are read from. *)
and waiting =
  | Written of written
  | Instance of instance
  | Given of { body : Ty.body; real : real }

and written = {
  kind : body_kind;
  items : item Offsets.t;  (** by where each starts *)
  within : t;
}

and instance = {
  of_ : Body_id.t;
  substitution : Ty.substitution;
  used_at : Source.Span.t;
  sizes : checked_in;
  asked_by : t;
}

and real = cyclic:(Symbol.t -> Ty.slot) -> Ty.substitution

and members_read = { declared : declared_member list; origin : body_origin }
(** What is known of a body once its members are read. *)

and body_origin =
  | Written_body of t
  | Instance_of of { from : Body_id.t; sizes : checked_in; asked_by : t }
  | Given_body

let add_nodiscard bodies ty mark =
  bodies.nodiscard <- Nodiscard_types.add ty mark bodies.nodiscard

let known_body { structs; progress; _ } id =
  if Body_progress.is_known progress id then Body_id.Map.find_opt id !structs
  else failwith "the members of a struct that are still being read"

let bodies ~structs ~enums ~nodiscard ~deprecated_members =
  let rec bodies =
    lazy
      (let structs = ref structs in
       let body_of id = known_body (Lazy.force bodies) id in
       let enumerators id =
         Body_id.Map.find_opt id (Lazy.force bodies).enums
         |> Option.value ~default:[]
       in
       {
         structs;
         enums;
         nodiscard;
         deprecated_members;
         progress = Body_progress.create ();
         with_reported_part = Body_id.Set.empty;
         layout_of = Layout.of_type (fun id -> Body_id.Map.find id !structs);
         is_assignable = Value_facts.is_assignable body_of;
         has_zero = Value_facts.has_zero body_of ~enumerators;
         has_size_zero = Value_facts.has_size_zero body_of;
         arrays_left = [];
       })
  in
  Lazy.force bodies

let store bodies =
  {
    met = [];
    left_to_others = Body_id.Set.empty;
    arrays = [];
    reported = [];
    bodies;
    member_declarations = [];
  }

let create target module_id place ~diagnostics ~bodies ~constant ~name ~tag
    ~declare =
  {
    target;
    module_id;
    place;
    owner = In_file [];
    name;
    tag;
    constant;
    declare;
    store = store bodies;
    diagnostics;
  }

let aside t = { t with store = store t.store.bodies }
let owner t = t.owner
let owned_by t owner = { t with owner }

let inside t owner ~constant ~name ~tag ~declare =
  { (owned_by t owner) with constant; name; tag; declare }

let known_bodies t = t.store.bodies
let structs t = !(t.store.bodies.structs)
let enums t = t.store.bodies.enums
let nodiscard (bodies : bodies) = bodies.nodiscard
let deprecated_members (bodies : bodies) = bodies.deprecated_members
let is_assignable t = t.store.bodies.is_assignable
let has_zero t = t.store.bodies.has_zero
let has_size_zero t = t.store.bodies.has_size_zero
let member_declarations t = t.store.member_declarations

let enumerators_of t id =
  Body_id.Map.find_opt id t.store.bodies.enums |> Option.value ~default:[]

let report t = Diagnostics.report t.diagnostics
let report_all t = Diagnostics.report_all t.diagnostics
let report_at t = Diagnostics.report_at t.diagnostics

let evaluate t purpose e =
  let { found; diagnostics } : evaluated = t.constant purpose e in
  report_all t diagnostics;
  found

let rejected_at t span diagnostic : Ty.t =
  report_at t span diagnostic;
  Error

let rejected t node diagnostic = rejected_at t (span node) diagnostic

let report_not_implemented t node what =
  report_at t (span node) (fun span -> Diagnostic.not_implemented span what)

let not_implemented t node what : Ty.t =
  report_not_implemented t node what;
  Error

(* Where C has a scope for the enumerators that is not the block's. *)
let without_enum t node =
  match Type.enumerators node with
  | [] -> ()
  | _ :: _ ->
      report_not_implemented t node
        "an `enum` body in the type of a parameter, a result, or an operand is"

(* Diagnostics *)

let cycle_in_constant name span =
  Diagnostic.error span ~label:"its value needs itself"
    (Format.asprintf "cycle detected when evaluating `%s`" name)

let member_twice name span ~earlier =
  Diagnostic.redeclared ~what:"member" name span ~earlier

let cycle_in_members ty span =
  Diagnostic.error span ~label:"this needs the members that it is a part of"
    (Format.asprintf "cycle detected when computing the members of `%a`" Ty.pp
       ty)

let case_without_name span =
  Diagnostic.error span ~label:"missing a name"
    ~notes:
      [ Note "a value is made with the name of its case: `{ .name = ... }`" ]
    "case of an enum union without a name"

let not_a_type span name =
  Diagnostic.error span ~label:"not a type"
    (Format.asprintf "invalid type `%s`" name)

let optional_of_other span ty =
  Diagnostic.error span ~label:"expected a pointer before this `?`"
    (Format.asprintf "type `%a` cannot be optional" Ty.pp ty)

let qualifier_before_optional text span =
  Diagnostic.error span
    ~label:(Format.asprintf "`?` after a `%s` pointer" text)
    ~notes:
      [ Help (Format.asprintf "write `%s` after the `?`: `T*? %s`" text text) ]
    (Format.asprintf "misplaced `%s` in the type of an optional pointer" text)

let length_not_positive span =
  Diagnostic.error span ~label:"expected at least one element"
    "array length is not greater than zero"

let not_in_array slot ({ size; alignment } : Layout.t) span =
  Diagnostic.error span
    ~label:
      (Format.asprintf "has size %a and alignment %d" Z.pp_print size alignment)
    ~notes:
      [
        Note
          (Format.asprintf "the second one would not be at a multiple of %d"
             alignment);
      ]
    (Format.asprintf "`%a` cannot be in an array or a slice" Ty.pp_slot slot)

let not_for_bits ty span =
  Diagnostic.error span ~label:"expected an integer type, `bool`, or an enum"
    (Format.asprintf "a bit-field cannot have type `%a`" Ty.pp ty)

let width_out_of_range ty ~most span =
  Diagnostic.error span
    ~label:(Format.asprintf "expected a width from 0 to %d" most)
    (Format.asprintf "bit-field width out of range for `%a`" Ty.pp ty)

let no_width span =
  Diagnostic.error span ~label:"no bits"
    ~notes:[ Note "`: 0` with no name starts a new unit" ]
    "a named bit-field cannot have a width of zero"

let too_narrow_for_enum ty range span =
  Diagnostic.error span ~label:"cannot hold every enumerator"
    ~notes:
      [
        Note
          (Format.asprintf "it has the values from %a" Integer.pp_range range);
      ]
    (Format.asprintf "bit-field is too narrow for `%a`" Ty.pp ty)

let nothing_to_count span =
  Diagnostic.error span ~label:"no initializer to count"
    "cannot infer the length of this array"

let contains_itself span =
  Diagnostic.error span ~label:"recursive without indirection"
    ~notes:[ Help "use a pointer, `T*` or `T*?`, to break the cycle" ]
    "recursive type has infinite size"

let array_of_itself span =
  Diagnostic.error span ~label:"recursive through an array"
    ~notes:
      [
        Note
          "as in C, an array needs the size of its elements, also behind a \
           pointer";
        Help "use a pointer to an element or a slice, `T*` or `T[]`";
      ]
    "the elements of an array need the type that is being defined"

let function_as_value ty span =
  Diagnostic.error span ~label:"not a pointer"
    ~notes:
      [ Help (Format.asprintf "use a pointer to the function: `%a*`" Ty.pp ty) ]
    "cannot use a function type by value"

let qualified_function text span =
  Diagnostic.error span ~label:"function type"
    ~notes:
      [
        Help
          (Format.asprintf "write a `%s` pointer to a function as `R(P)* %s`"
             text text);
      ]
    (Format.asprintf "a function type cannot be `%s`" text)

let restrict_of_other ty span =
  Diagnostic.error span ~label:"expected a pointer to an object"
    (Format.asprintf "type `%a` cannot be `restrict`" Ty.pp ty)

let invalid_underlying span ~label =
  Diagnostic.error span ~label "invalid underlying type for an enum"

let underlying_not_integer ty span =
  invalid_underlying span
    ~label:(Format.asprintf "expected an integer type, found `%a`" Ty.pp ty)

let underlying_not_named span =
  invalid_underlying span ~label:"expected an integer type"

let enumerator_does_not_fit span ~name ~value underlying =
  Diagnostic.error span
    ~label:(Format.asprintf "has the value `%a`" Z.pp_print value)
    (Format.asprintf "enumerator `%s` does not fit in `%a`" name Integer.pp
       underlying)

let too_many_cases span tag =
  Diagnostic.error span ~label:"no tag value left for this case"
    (Format.asprintf "too many cases for an enum union with tag `%a`" Integer.pp
       tag)

let no_type_for_enumerators span =
  Diagnostic.error span ~label:"its values do not all fit in one type"
    "no integer type can hold every enumerator of this enum"

let size_not_known name span ~label ~note =
  Diagnostic.error span ~label
    ~notes:
      [
        Note note; Help (Format.asprintf "use it behind a pointer: `%s*`" name);
      ]
    (Format.asprintf "the size of `%s` is not known" name)

let incomplete_in_c ty span =
  let name = Format.asprintf "%a" Ty.pp ty in
  size_not_known name span ~label:"size not known here"
    ~note:
      "its header does not say what is in it, or uses something that is not \
       implemented yet"

let abstract_type symbol ~note span =
  size_not_known (Symbol.name symbol) span ~label:"abstract type" ~note

let abstract_in path symbol =
  let note =
    Format.asprintf "the module type of `%s` does not say what it is"
      (String.concat "::" path)
  in
  abstract_type symbol ~note

(* The code of a functor is made when it is applied, and then the types of its
   parameters are known. *)
let incomplete_in_module symbol =
  match Symbol.owner symbol with
  | Parameter _ -> None
  | In_file _ ->
      let note =
        Format.asprintf "only `%s.clm` knows its definition"
          (Symbol.Module_id.name (Symbol.module_id symbol))
      in
      Some (abstract_type symbol ~note)
  | Module path | Functor { path = _ :: _ as path; _ } ->
      Some (abstract_in path symbol)
  | (Functor { path = []; _ } | Application _) as owner ->
      Some (fun span -> abstract_in (Symbol.Owner.path owner) symbol span)
  | Module_type ->
      let note = "the module type does not say what it is" in
      Some (abstract_type symbol ~note)

(* Every module's structs have a body, though it may be waiting. *)
let incomplete t (ty : Ty.t) =
  match ty with
  | Abstract symbol -> incomplete_in_module symbol
  | (Struct id | Union id)
    when Symbol.Module_id.equal (Body_id.module_id id) Symbol.Module_id.c
         && not (Body_id.Map.mem id (structs t)) ->
      Some (incomplete_in_c ty)
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Array _ | Slice _
  | Error ->
      None

let layout_of t ty =
  match incomplete t ty with
  | Some _ -> None
  | None -> Some (t.store.bodies.layout_of ty)

(* Types *)

(* How many times each keyword of an integer type is written. *)
type integer_keywords = {
  char : int;
  short : int;
  long : int;
  int : int;
  signed : int;
  unsigned : int;
}

let count_integer_keywords keywords =
  let add counts : Token.kind -> integer_keywords = function
    | Char -> { counts with char = counts.char + 1 }
    | Short -> { counts with short = counts.short + 1 }
    | Long -> { counts with long = counts.long + 1 }
    | Int -> { counts with int = counts.int + 1 }
    | Signed -> { counts with signed = counts.signed + 1 }
    | Unsigned -> { counts with unsigned = counts.unsigned + 1 }
    | _ -> counts
  in
  List.fold
    ~init:{ char = 0; short = 0; long = 0; int = 0; signed = 0; unsigned = 0 }
    add keywords

(* As in C, the keywords of an integer type can be in any order. *)
let integer t keywords : Integer.t option =
  let count = count_integer_keywords keywords in
  let rank : Integer.rank option =
    match (count.char, count.short, count.long, count.int) with
    | 1, 0, 0, 0 -> Some Char
    | 0, 1, 0, (0 | 1) -> Some Short
    | 0, 0, 0, (0 | 1) -> Some Int
    | 0, 0, 1, (0 | 1) -> Some Long
    | 0, 0, 2, (0 | 1) -> Some Long_long
    | _ -> None
  in
  match (rank, count.signed, count.unsigned) with
  | Some Char, 0, 0 -> Some (Plain_char t.target.char)
  | Some rank, (0 | 1), 0 -> Some (Ranked (rank, Signed))
  | Some rank, 0, 1 -> Some (Ranked (rank, Unsigned))
  | _ -> None

let is_of_integer : Token.kind -> bool = function
  | Char | Short | Int | Long | Signed | Unsigned -> true
  | _ -> false

let basic t node =
  let keywords =
    Ty_basic.keywords node |> List.map (fun (k : Token.t) -> k.kind)
  in
  let name = keywords |> List.map Token.to_string |> String.concat " " in
  match keywords with
  | [ Bool ] -> Ty.Bool
  | [ Void ] -> Void
  | [ Float ] -> Floating Float
  | [ Double ] -> Floating Double
  | [ Long; Double ] | [ Double; Long ] ->
      Floating (Long_double t.target.long_double)
  | _ when List.for_all is_of_integer keywords -> (
      match integer t keywords with
      | Some ty -> Integer ty
      | None -> rejected t node (fun span -> not_a_type span name))
  | _ -> not_implemented t node (Format.asprintf "the type `%s` is" name)

let wait_for_members t id waiting =
  t.store.met <- id :: t.store.met;
  Body_progress.wait t.store.bodies.progress id waiting

let wait_for_written t id kind members =
  let item declaration =
    let at =
      match declaration with
      | Member_declaration node -> span node
      | Member_static_assert node -> span node
      | Member_error node -> span node
    in
    at
    |> Option.map (fun ({ start; _ } as item_span : Source.Span.t) ->
        (start, { declaration; item_span; item_progress = Not_read }))
  in
  let items = List.filter_map item members |> List.to_seq |> Offsets.of_seq in
  wait_for_members t id (Written { kind; items; within = t })

let struct_ t ~name node : Ty.t =
  let body kind start =
    let id = Body_id.make ~owner:t.owner t.module_id t.place ~start ~name in
    wait_for_written t id kind (Ty_struct.members node);
    id
  in
  match (Ty_struct.kind node, span node) with
  | Some Struct, Some { start; _ } -> Struct (body Struct_body start)
  | Some Union, Some { start; _ } -> Union (body Union_body start)
  | None, _ | _, None -> Error

(* Enum unions *)

(* The tag is an `int` if no type is written for it. *)
let enum_union t fixed_type ~name node : Ty.t =
  let tag =
    match Ty_enum_union.underlying node with
    | None -> Some Integer.int
    | Some written -> fixed_type t written
  in
  match (tag, span node) with
  | Some tag, Some { start; _ } ->
      let id = Body_id.make ~owner:t.owner t.module_id t.place ~start ~name in
      wait_for_written t id
        (Enum_union_body { tag })
        (Ty_enum_union.members node);
      Enum_union id
  | None, _ | _, None -> Error

(* Enums *)

type enumerator = {
  token : Token.t;
  name : string;
  known : Integer.typed_value;
}

let as_int_if_it_fits ({ ty; value } : Integer.typed_value) :
    Integer.typed_value =
  { ty = (if Integer.fits Integer.int value then Integer.int else ty); value }

let constant_after ({ ty; value } : Integer.typed_value) : Integer.typed_value =
  let value = Z.succ value in
  { ty = Integer.for_next_enumerator ty value; value }

(* How far the value of one enumerator of the body being read is. *)
type enumerator_progress =
  | Not_reached
  | Evaluating
  | Valued of Integer.typed_value

(* As in C, each has a value one more than the one before, unless it is given
   one. As any name at module level, an enumerator can be used above where it is
   declared, so the values are found on demand, as types are. In
   [enum { A, B = C + 5, C }]:

     asked for    needs    value    then
     A                     0
     B            C        C + 5    C is asked for while B is [Evaluating]
     C            B        B + 1    B is [Evaluating]: a cycle

   [enumerator_values t ~fixed nodes] is a function that gives the value of the
   enumerator at an index of [nodes], and evaluates it if it is [Not_reached].
   It is [None] for one that is [Evaluating], which it reports. Until the body
   ends the values have the integer types that C23 gives them, and not yet the
   type of the enum. *)
let enumerator_values t ~fixed nodes =
  let in_fixed constant =
    match fixed with
    | Some ty -> { constant with Integer.ty }
    | None -> constant
  in
  let progress = Array.make (Array.length nodes) Not_reached in
  let first = in_fixed { ty = Integer.int; value = Z.zero } in
  let report_cycle k =
    match Enumerator.name nodes.(k) with
    | Some ({ span; _ } as token) ->
        Token.name token
        |> Option.iter (fun name -> report t (cycle_in_constant name span))
    | None -> ()
  in
  (* One whose value was reported goes on from what is known, so that a cycle
     is not reported again through the one before it. *)
  let after_known k =
    match if k = 0 then Not_reached else progress.(k - 1) with
    | Valued known -> constant_after known
    | Not_reached | Evaluating -> first
  in
  let rec value k =
    match progress.(k) with
    | Valued known -> Some known
    | Evaluating ->
        report_cycle k;
        None
    | Not_reached ->
        progress.(k) <- Evaluating;
        let known = in_fixed (evaluated k) in
        progress.(k) <- Valued known;
        Some known
  and evaluated k =
    match Enumerator.value nodes.(k) with
    | None when k = 0 -> first
    | None -> Option.fold ~none:first ~some:constant_after (value (k - 1))
    | Some e -> (
        match evaluate t Enumerator e with
        | Some found -> as_int_if_it_fits found
        | None -> after_known k)
  in
  value

(* Each is handed to [declare] before any value is evaluated, so that a name of
   the body can be found from the value of another. *)
let enumerators t ~fixed node =
  let nodes = Array.of_list (Ty_enum.enumerators node) in
  let value = enumerator_values t ~fixed nodes in
  let named k (token : Token.t) =
    Token.name token |> Option.map (fun name -> (k, token, name))
  in
  let names =
    nodes |> Array.to_list
    |> List.mapi (fun k node -> Option.bind (Enumerator.name node) (named k))
    |> List.filter_map Fun.id
  in
  List.iter
    (fun (k, token, _) ->
      t.declare (Being_read { token; value = (fun () -> value k) }))
    names;
  Array.iteri (fun k _ -> ignore (value k)) nodes;
  names
  |> List.map (fun (k, token, name) ->
      match value k with
      | Some known -> { token; name; known }
      | None -> failwith "an enumerator with no value after its body")

let check_fits t underlying { token; name; known = { value; _ } } =
  if not (Integer.fits underlying value) then
    report t (enumerator_does_not_fit token.span ~name ~value underlying)

let type_for_values t node found =
  let found =
    Integer.for_enumerators (List.map (fun { known; _ } -> known.value) found)
  in
  if Option.is_none found then report_at t (span node) no_type_for_enumerators;
  found

let define_enum t (enum : Ty.enum) found =
  let named { name; known; _ } : Ty.enumerator =
    { name; value = known.value }
  in
  t.store.bodies.enums <-
    Body_id.Map.add enum.id (List.map named found) t.store.bodies.enums;
  found
  |> List.iter (fun { token; known; _ } ->
      t.declare (Read { token; enum; value = known.value }))

(* As in C compilers, an enum with no fixed type and no negative value is laid
   out as unsigned, so that no bit is lost to a sign. For [enum { A, B, C, D }]
   a bit-field of 2 bits has the values from 0 to 3, and with a sign it would
   have those from -2 to 1. *)
let type_in_bits ~fixed underlying found =
  let is_negative { known; _ } = Z.sign known.value < 0 in
  match fixed with
  | Some fixed -> fixed
  | None when List.exists is_negative found -> underlying
  | None -> Integer.unsigned underlying

let enum t fixed_type ~name node : Ty.t =
  let written = Ty_enum.underlying node in
  let fixed = Option.bind written (fixed_type t) in
  let found = enumerators t ~fixed node in
  let underlying =
    match written with
    | None -> type_for_values t node found
    | Some _ ->
        Option.iter (fun ty -> List.iter (check_fits t ty) found) fixed;
        fixed
  in
  match (underlying, span node) with
  | Some underlying, Some { start; _ } ->
      let id = Body_id.make ~owner:t.owner t.module_id t.place ~start ~name in
      let in_bits = type_in_bits ~fixed underlying found in
      let enum : Ty.enum = { id; underlying; in_bits } in
      define_enum t enum found;
      Enum enum
  | None, _ | _, None -> Error

let named t node =
  match (Ty_name.args node, Ty_name.path node) with
  | _ :: _, _ -> Ty.mutable_ (not_implemented t node "type arguments are")
  | [], Some path -> t.name t path
  | [], None -> Ty.mutable_ Error

(* The type written after `enum :`, where C has only the name of one. *)
let fixed_type t node : Integer.t option =
  let not_integer ty =
    report_at t (span node) (underlying_not_integer ty);
    None
  in
  let integer ({ ty; _ } : Ty.slot) =
    match ty with
    | Integer ty -> Some ty
    | Error -> None
    | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Function _
    | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
    | Slice _ ->
        not_integer ty
  in
  match Type.structure node with
  | None -> None
  | Some
      ( Ty_specifier (Spec_name name)
      | Ty_qualified { ty = Ty_specifier (Spec_name name); _ } ) ->
      integer (named t name)
  | Some
      ( Ty_specifier (Spec_basic basic_)
      | Ty_qualified { ty = Ty_specifier (Spec_basic basic_); _ } ) ->
      integer (Ty.mutable_ (basic t basic_))
  | Some _ ->
      report_at t (span node) underlying_not_named;
      None

let specifier t ~name = function
  | Spec_name node -> named t node
  | Spec_basic node -> Ty.mutable_ (basic t node)
  | Spec_error _ -> Ty.mutable_ Error
  | Spec_struct node -> Ty.mutable_ (struct_ t ~name node)
  | Spec_enum node -> Ty.mutable_ (enum t fixed_type ~name node)
  | Spec_enum_union node -> Ty.mutable_ (enum_union t fixed_type ~name node)
  | Spec_tag node ->
      Ty_tag.path node
      |> Option.fold ~none:(Ty.mutable_ Error) ~some:(t.tag t node)
  | Spec_typeof node -> Ty.mutable_ (not_implemented t node "`typeof` is")

(* A pointer to [slot]. One to an [Error] is an [Error] too, so that a mistake
   in `Missing*` is reported once and not again where the pointer is used. *)
let pointer (slot : Ty.slot) =
  match slot.ty with
  | Error -> Ty.mutable_ Error
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Slice _ ->
      Ty.mutable_ (Ty.pointer_to slot)

let optional t suffix (slot : Ty.slot) : Ty.t =
  match (slot.ty, Ty.qualifiers_text (Ty.qualifiers slot)) with
  | Pointer _, Some qualifier ->
      rejected t suffix (qualifier_before_optional qualifier)
  | (Pointer _ as ty), None -> Optional ty
  | Error, _ -> Error
  | ( (( Integer _ | Floating _ | Bool | Void | Optional _ | Nullptr
       | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
       | Array _ | Slice _ ) as inner),
      _ ) ->
      rejected t suffix (fun span ->
          optional_of_other span (Ty.drop_outer_restrict inner))

let not_function t node (slot : Ty.slot) =
  match slot.ty with
  | Function _ as ty -> Ty.mutable_ (rejected t node (function_as_value ty))
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _
  | Error ->
      slot

(* The type of a value, though its size need not be known. *)
let object_ t node (slot : Ty.slot) =
  match slot.ty with
  | Void -> Ty.mutable_ (not_implemented t node "values of type `void` are")
  | Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Slice _ | Error ->
      not_function t node slot

(* What an array or a slice has several of. Only a typedef of a C header gives a
   place another alignment, and the struct in it is known from the start. *)
let several t node (slot : Ty.slot) =
  match slot.alignment with
  | Own | Less _ -> slot
  | More _ ->
      let layout =
        t.store.bodies.layout_of slot.ty |> Layout.with_alignment slot.alignment
      in
      if Layout.can_be_in_array layout then slot
      else Ty.mutable_ (rejected t node (not_in_array slot layout))

let complete t node (slot : Ty.slot) =
  match incomplete t slot.ty with
  | Some diagnostic -> Ty.mutable_ (rejected t node diagnostic)
  | None -> object_ t node slot

(* What is written at one level of a type: only the last `const` of
   `const int* const` for the level of the pointer. *)
let qualifiers_of (tokens : Token.t list) : Ty.qualifiers =
  let has kind =
    List.exists (fun (token : Token.t) -> token.kind = kind) tokens
  in
  {
    access =
      {
        constness = (if has Const then Const else Mutable);
        volatility = (if has Volatile then Volatile else Stable);
      };
    aliasing = (if has Restrict then Restrict else May_alias);
  }

let array_of t ~at length (element : Ty.slot) =
  let rejected diagnostic =
    report_at t at diagnostic;
    Ty.mutable_ Error
  in
  if Z.sign length <= 0 then rejected length_not_positive
  else if Z.geq length Layout.limit then rejected Size_errors.too_many_elements
  else
    let slot = Ty.array element (Z.to_int length) in
    Option.iter
      (fun span ->
        t.store.arrays <-
          { whole = slot.ty; element = element.ty; origin = Written span }
          :: t.store.arrays)
      at;
    slot

let written_array t e element =
  match evaluate t Length e with
  | Some { value = length; _ } -> array_of t ~at:(expr_span e) length element
  | None -> Ty.mutable_ Error

let qualified t ~at (qualifiers : Ty.qualifiers) (slot : Ty.slot) =
  match (qualifiers.aliasing, Ty.qualifiers_text qualifiers, slot.ty) with
  | Restrict, _, ty when not (Ty.can_be_restrict ty) ->
      Ty.mutable_ (rejected_at t at (restrict_of_other ty))
  | _, Some qualifier, Function _ ->
      Ty.mutable_ (rejected_at t at (qualified_function qualifier))
  | (Restrict | May_alias), (Some _ | None), _ -> Ty.qualify qualifiers slot

let inferred t decl ~from ty =
  let qualifiers = qualifiers_of (Var_decl.qualifiers decl) in
  let at = expr_span from in
  qualified t ~at qualifiers (Ty.mutable_ ty)

(* The slot for a type as it is written. The tree has the last thing written on
   the outside, so this goes in to the specifier first and builds the slot on
   the way out. See the diagram in `elaborate.mli`.

   [name] is for a struct that is the whole of the type: `Point` in
   `type Point = struct { int x; };`. In `type Points = struct { int x; }*;` the
   struct is only a part, and has no name. *)
let rec structure t node ~name = function
  | Ty_specifier s -> specifier t ~name s
  | Ty_qualified { qualifiers; ty } ->
      structure t node ~name ty
      |> qualified t ~at:(span node) (qualifiers_of qualifiers)
  | Ty_pointer { pointee; _ } -> pointer (structure t node ~name:None pointee)
  | Ty_optional { suffix; inner } ->
      Ty.mutable_ (optional t suffix (structure t node ~name:None inner))
  | Ty_array { length = Length length; elem; _ } ->
      written_array t length (element t node elem)
  | Ty_array { suffix; length = Length_inferred; elem } ->
      ignore (element t node elem);
      Ty.mutable_ (rejected t suffix nothing_to_count)
  | Ty_slice { elem; _ } -> Ty.mutable_ (Ty.slice_of (element t node elem))
  | Ty_function { suffix; result } ->
      Ty.mutable_ (Function (signature t node suffix result))

and element t node written =
  structure t node ~name:None written |> complete t node |> several t node

and signature t node suffix result : Ty.signature =
  let result_ty = structure t node ~name:None result |> not_function t node in
  if not (Ty.is_error result_ty.ty) then
    report_all t (Qualifiers_without_effect.result result);
  {
    result = Ty.drop_outer_restrict result_ty.ty;
    params =
      Iarray.of_list
        (List.map
           (fun p -> param_of_function_type t p)
           (Fn_suffix.params suffix));
    is_variadic = Option.is_some (Fn_suffix.variadic suffix);
  }

and param t node : Ty.t =
  match Param.ty node with
  | None -> Error
  | Some ty ->
      without_enum t ty;
      (any t ty ~name:None |> object_ t ty).ty

(* What is about the parameter itself means nothing in a function type, which
   has no body. *)
and param_of_function_type t node =
  let ty = param t node in
  (match Option.bind (Param.ty node) Type.structure with
  | Some written when not (Ty.is_error ty) ->
      report_all t (Qualifiers_without_effect.param Function_type written)
  | Some _ | None -> ());
  ty

and any t node ~name =
  Type.structure node
  |> Option.fold ~none:(Ty.mutable_ Error) ~some:(structure t node ~name)

let result t node =
  without_enum t node;
  Ty.drop_outer_restrict (any t node ~name:None |> not_function t node).ty

(* The parser has reported a qualifier of the whole type, as in
   `type Key = const int;`. It is left out, so that `Key` is an `int` and no use
   of it is reported too. The qualifier of an array is that of its elements. *)
let rec without_qualifiers = function
  | Ty_qualified { ty; _ } -> without_qualifiers ty
  | Ty_array ({ elem; _ } as array) ->
      Ty_array { array with elem = without_qualifiers elem }
  | (Ty_specifier _ | Ty_pointer _ | Ty_optional _ | Ty_slice _ | Ty_function _)
    as ty ->
      ty

let definition t ~name node =
  Type.structure node
  |> Option.fold ~none:(Ty.mutable_ Error) ~some:(fun ty ->
      structure t node ~name:(Some name) (without_qualifiers ty))

let definition_of_abstract t ~name node =
  definition t ~name node |> object_ t node

let operand t node =
  without_enum t node;
  any t node ~name:None |> complete t node

let value t node = any t node ~name:None |> complete t node
let value_named t path = t.name t path |> complete t path

(* Where a value with no designator goes in [count]: after the index before it,
   or not known after a nested designator or an index that has no value. *)
type next_index = At of Z.t | After_nested | Unknown

(* The length that an initializer gives an array: one more than the largest
   index that is given a value, as in C. For [{ [2] = 7, [0] = 5, 6 }]:

     item       index    length so far    next index
                         0                0
     [2] = 7    2        3                3
     [0] = 5    0        3                1
     6          1        3                2

   The checker reports a negative index and a designator of a member. After
   [[0].x] a value can be for the next member of the element, which has no types
   here, so the next index is [After_nested]. Each index is evaluated, also
   after one that has no value, as [Resolve] leaves what is wrong in them to
   this. *)
let count t braced =
  let index_of item ~next =
    match
      (Init_item.designators item |> List.map Designator.designation, next)
    with
    | [], At index -> Some index
    | [], After_nested ->
        report_not_implemented t item
          "counting elements after a nested designator is";
        None
    | [], Unknown -> None
    | Some (Designate_index e) :: _, _ ->
        evaluate t Index e
        |> Option.map (fun ({ value; _ } : Integer.typed_value) ->
            Z.max Z.zero value)
    | (Some (Designate_member _) | None) :: _, (After_nested | Unknown) ->
        Some Z.zero
    | (Some (Designate_member _) | None) :: _, At index -> Some index
  in
  let add (length, next) item =
    let index = index_of item ~next in
    let next =
      match (index, Init_item.designators item) with
      | Some index, ([] | [ _ ]) -> At (Z.succ index)
      | Some _, _ :: _ :: _ -> After_nested
      | None, _ -> Unknown
    in
    let length =
      match (length, index) with
      | Some length, Some index -> Some (Z.max length (Z.succ index))
      | Some _, None | None, _ -> None
    in
    (length, next)
  in
  let length, _ =
    Expr_braced.items braced |> List.fold ~init:(Some Z.zero, At Z.zero) add
  in
  length

let counted_array t suffix initializer_ element =
  match initializer_ with
  | None -> Ty.mutable_ (rejected t suffix nothing_to_count)
  | Some (Expr_braced braced) ->
      count t braced
      |> Option.fold ~none:(Ty.mutable_ Error) ~some:(fun length ->
          array_of t ~at:(span braced) length element)
  | Some _ ->
      Ty.mutable_
        (not_implemented t suffix "counting the elements of this initializer is")

let variables t node variables =
  let slot =
    match Type.structure node with
    | Some (Ty_array { suffix; length = Length_inferred; elem }) ->
        let element = element t node elem in
        fun v -> counted_array t suffix (Variable.initializer_ v) element
    | Some _ | None -> Fun.const (value t node)
  in
  List.map (fun v -> (v, slot v)) variables

let either t node =
  let rec structure = function
    | Either_name path -> value_named t path
    | Either_array { length = None; _ } -> Ty.mutable_ Error
    | Either_array { length = Some length; elem } ->
        written_array t length (structure elem)
    | Either_function { result; params } ->
        let passed ty = (structure ty).ty in
        let params = Iarray.of_list (List.map passed params) in
        let result = passed result in
        Ty.mutable_ (Function { params; result; is_variadic = false })
        |> complete t node
  in
  Type_or_expr.as_type node
  |> Option.fold ~none:(Ty.mutable_ Error) ~some:structure

(* Structs and unions *)

let laid_out_as (ty : Ty.t) : Ty.t option =
  match ty with
  | Integer _ | Bool -> Some ty
  | Enum { in_bits; _ } -> Some (Integer in_bits)
  | Floating _ | Void | Pointer _ | Optional _ | Nullptr | Function _ | Struct _
  | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ | Error ->
      None

let widest : Ty.t -> int = function
  | Integer integer -> Integer.width integer
  | _ -> 1

(* The values that a bit-field has, if they are not all those of its enum. *)
let too_narrow_range t (ty : Ty.t) ~width =
  match ty with
  | Enum { id; in_bits; _ } ->
      let range = Integer.bit_field_range in_bits ~bits:width in
      let is_held ({ value; _ } : Ty.enumerator) = Integer.is_in range value in
      if List.for_all is_held (enumerators_of t id) then None else Some range
  | _ -> None

(* The bits of a member, unless something is wrong with them. *)
let bits t ~name (slot : Ty.slot) width : Ty.bits option =
  let at = expr_span width in
  let rejected diagnostic =
    report_at t at diagnostic;
    None
  in
  let of_width laid_out_as width : Ty.bits option =
    let most = widest laid_out_as in
    if Z.sign width < 0 || Z.gt width (Z.of_int most) then
      rejected (width_out_of_range slot.ty ~most)
    else
      let width = Z.to_int width in
      let bits : Ty.bits = { width; laid_out_as } in
      match name with
      | None -> Some bits
      | Some _ when width = 0 -> rejected no_width
      | Some _ -> (
          match too_narrow_range t slot.ty ~width with
          | Some range -> rejected (too_narrow_for_enum slot.ty range)
          | None -> Some bits)
  in
  match laid_out_as slot.ty with
  | None when Ty.is_error slot.ty -> None
  | None -> rejected (not_for_bits slot.ty)
  | Some laid_out_as ->
      evaluate t Width width
      |> Option.and_then (fun ({ value; _ } : Integer.typed_value) ->
          of_width laid_out_as value)

let bit_field t kind slot ~deprecated node width =
  match (kind, span node) with
  | _, None -> None
  | Enum_union_body _, _ ->
      report_not_implemented t node "bit-fields are";
      None
  | (Struct_body | Union_body), Some span -> (
      let name_token = Member_declarator.name node in
      let name = Option.bind name_token Token.name in
      let name_span =
        Option.map (fun (token : Token.t) -> token.span) name_token
      in
      match (bits t ~name slot width, name) with
      | Some bits, Some _ ->
          Some
            {
              member = { name; slot; bits = Some bits; is_unaligned = false };
              span;
              name_span;
              deprecated;
            }
      | Some bits, None ->
          let slot = Ty.mutable_ slot.ty in
          Some
            {
              member = { name; slot; bits = Some bits; is_unaligned = false };
              span;
              name_span;
              deprecated;
            }
      (* It is still a member, so that its uses are not reported. *)
      | None, Some _ ->
          let slot = Ty.mutable_ Error in
          Some
            {
              member = { name; slot; bits = None; is_unaligned = false };
              span;
              name_span;
              deprecated;
            }
      | None, None -> None)

let member t kind slot ~deprecated node =
  let name_token = Member_declarator.name node in
  match (Member_declarator.width node, name_token) with
  | Some width, _ -> bit_field t kind slot ~deprecated node width
  | None, Some ({ span = name_span; _ } as token) -> (
      match (Token.name token, span node) with
      | Some name, Some span ->
          Some
            {
              member =
                { name = Some name; slot; bits = None; is_unaligned = false };
              span;
              name_span = Some name_span;
              deprecated;
            }
      | None, _ | _, None -> None)
  | None, None -> None

(* A case that holds nothing is `void`. *)
let member_type t kind node =
  let slot = any t node ~name:None in
  match (kind, slot.ty) with
  | Enum_union_body _, Void -> Ty.mutable_ Void
  | (Struct_body | Union_body | Enum_union_body _), _ -> complete t node slot

(* The parser has reported any other member with no name. *)
let anonymous_body node =
  match Option.and_then Type.structure (Member.ty node) with
  | Some (Ty_specifier (Spec_struct body)) -> Some body
  | Some
      ( Ty_specifier
          ( Spec_basic _ | Spec_name _ | Spec_enum _ | Spec_enum_union _
          | Spec_tag _ | Spec_typeof _ | Spec_error _ )
      | Ty_qualified _ | Ty_array _ | Ty_pointer _ | Ty_optional _ | Ty_slice _
      | Ty_function _ )
  | None ->
      None

let anonymous t kind slot node =
  match (kind, anonymous_body node, span node) with
  | (Struct_body | Union_body), Some _, Some span ->
      [
        {
          member = { name = None; slot; bits = None; is_unaligned = false };
          span;
          name_span = None;
          deprecated = None;
        };
      ]
  | Enum_union_body _, Some _, Some span ->
      report t (case_without_name span);
      []
  | _, _, _ -> []

let members t kind = function
  | Member_static_assert node ->
      report_not_implemented t node "`static_assert` is";
      []
  | Member_error _ -> []
  | Member_declaration node -> (
      report_all t (Annotation.alignas (Member.alignas node));
      let slot =
        Member.ty node
        |> Option.fold ~none:(Ty.mutable_ Error) ~some:(member_type t kind)
      in
      match Member.declarators node with
      | [] -> anonymous t kind slot node
      | declarators ->
          let deprecated = Attributes.deprecated (Member.attributes node) in
          List.filter_map (member t kind slot ~deprecated) declarators)

(* The names that a body declares, each once, with those in its anonymous
   members: `x`, `whole` and `part` for

     struct { int x; union { int whole; float part; }; }

   One that is declared twice in an anonymous member is reported for its own
   body. *)
let rec declared_names = function
  | Member_static_assert _ | Member_error _ -> []
  | Member_declaration node -> (
      match (Member.declarators node, anonymous_body node) with
      | [], Some body ->
          Ty_struct.members body
          |> List.concat_map declared_names
          |> List.fold ~init:String.Map.empty (fun names (name, span) ->
              if String.Map.mem name names then names
              else String.Map.add name span names)
          |> String.Map.bindings
      | declarators, _ ->
          declarators
          |> List.filter_map (fun node ->
              match
                ( Option.and_then Token.name (Member_declarator.name node),
                  span node )
              with
              | Some name, Some span -> Some (name, span)
              | _ -> None))

let report_repeated t members =
  let check earlier (name, span) =
    match String.Map.find_opt name earlier with
    | Some first ->
        report t (member_twice name span ~earlier:first);
        earlier
    | None -> String.Map.add name span earlier
  in
  members
  |> List.concat_map declared_names
  |> List.fold ~init:String.Map.empty check
  |> ignore

let set_body bodies id body =
  bodies.structs := Body_id.Map.add id body !(bodies.structs)

let type_of_body id : Ty.body -> Ty.t = function
  | Members _ -> Struct id
  | Alternatives _ -> Union id
  | Cases _ -> Enum_union id

let body_of bodies id =
  match Body_id.Map.find_opt id !(bodies.structs) with
  | Some body -> body
  | None -> failwith "a struct whose members are not read"

let type_of bodies id = type_of_body id (body_of bodies id)

let body_of_kind kind members : Ty.body =
  match kind with
  | Struct_body -> Members { members; layout = None }
  | Union_body -> Alternatives { members; layout = None }
  | Enum_union_body { tag } -> Cases { tag; cases = members }

(* The tag of a case is its place among them, so an [enum union : unsigned char]
   can have 256. The first case with no tag left is reported. *)
let check_tags t kind members =
  match kind with
  | Struct_body | Union_body -> ()
  | Enum_union_body { tag } ->
      members
      |> List.iteri (fun index { span; _ } ->
          if Z.equal (Z.of_int index) (Z.succ (Integer.max tag)) then
            report t (too_many_cases span tag))

let note_member_declarations t body_id members =
  let site : Named.site = Declares_here (Named.body_written_in body_id) in
  members
  |> List.iteri (fun index { member; name_span; deprecated; _ } ->
      match (member.name, name_span) with
      | Some name, Some span ->
          let declaration : Named.name =
            {
              span;
              referent = Member { body_id; index };
              site;
              bound_in = None;
              deprecated =
                Option.map
                  (fun says : Named.deprecated -> { name; kind = Member; says })
                  deprecated;
            }
          in
          t.store.member_declarations <-
            declaration :: t.store.member_declarations
      | None, _ | _, None -> ())

(* An array in a type of an instance is not written there, so it gets here in
   another way than those of [array_of]. For `many(bytes)`, where [many] has

     int count(elem::Key[1000]* keys);

   [ty] is the type of [count], and the array that is added is the
   `bytes::Key[1000]`. One in the `Key` of `bytes` itself is not added, as
   [bytes] has been checked. The whole array can also stand for an abstract type,
   as in [Parameter_types], and then nothing has a size. *)
let rec check_instantiated t substitution ~used_at (ty : Ty.t) =
  let add = check_instantiated t substitution ~used_at in
  match ty with
  | Array { element = from_element; _ } as from ->
      (match (Ty.substitute substitution (Ty.mutable_ from)).ty with
      | Array { element; _ } as whole ->
          let origin = Made { from; used_at } in
          t.store.arrays <- { whole; element; origin } :: t.store.arrays
      | _ -> ());
      add from_element
  | Pointer { pointee = ty; _ } | Slice { element = ty; _ } | Optional ty ->
      add ty
  | Function { params; result; is_variadic = _ } ->
      add result;
      Iarray.iter add params
  | Integer _ | Floating _ | Bool | Void | Nullptr | Enum _ | Struct _ | Union _
  | Enum_union _ | Abstract _ | Error ->
      ()

(* Reading the members of a body. Each function gives [None] if something that
   it needs is being read further out. *)

let needs_of members =
  List.concat_map
    (fun ({ slot; _ } : Ty.member) -> Ty.bodies_needed_first slot.ty)
    members

let read_declared declared origin : members_read Body_progress.members =
  {
    found = { declared; origin };
    needs = needs_of (List.map (fun { member; _ } -> member) declared);
  }

let read_item { within; kind; _ } item =
  match item.item_progress with
  | Item_read members -> Some members
  | Item_being_read -> None
  | Not_read ->
      item.item_progress <- Item_being_read;
      let members = members within kind item.declaration in
      item.item_progress <- Item_read members;
      Some members

let read_written bodies id ({ kind; items; within } as written) =
  let read_all =
    Offsets.fold
      (fun _ item read ->
        Option.bind read (fun read ->
            read_item written item
            |> Option.map (fun members -> List.rev_append members read)))
      items (Some [])
  in
  read_all
  |> Option.map (fun read ->
      let declared = List.rev read in
      let members = List.map (fun { member; _ } -> member) declared in
      report_repeated within
        (Offsets.bindings items
        |> List.map (fun (_, { declaration; _ }) -> declaration));
      check_tags within kind declared;
      set_body bodies id (body_of_kind kind (Iarray.of_list members));
      note_member_declarations within id declared;
      bodies.deprecated_members <-
        Deprecated_members.add id
          (List.map (fun { deprecated; _ } -> deprecated) declared)
          bodies.deprecated_members;
      read_declared declared (Written_body within))

(* A type of the module's own interface, with what this file defines put in it.
   That cannot be known while it is being defined. *)
let read_given bodies id body (real : real) =
  let needs_itself = ref false in
  let cyclic _ =
    needs_itself := true;
    Ty.mutable_ Error
  in
  let body = Ty.substitute_body (real ~cyclic) body in
  if !needs_itself then None
  else (
    set_body bodies id body;
    let members = Iarray.to_list (Ty.members_of body) in
    Some
      {
        Body_progress.found = { declared = []; origin = Given_body };
        needs = needs_of members;
      })

(* The type of a member that has the struct in it becomes [Error], so that
   nothing after this meets a value with no end:

     type A = struct { B b; };
     type B = struct { A a; };

   Here only the member of `B` is reported, as [B] is the last one in the file.
   Once its type is [Error], the other struct has an end.

   An anonymous member is left alone, as its own body is checked too and has the
   name to report, here `next`. The members of what stands for it are looked for,
   so it has to be a struct or a union:

     type Node = struct { struct { Node next; }; };

   A pointer to an array of it, as in

     type Node = struct { Node[3]* next; };

   has an end, but C can't declare it: `struct Node ( *next)[3];` needs the size of
   a `Node`. *)
let without_itself bodies id ~report ({ member; span; _ } as declared) =
  let message =
    if Ty.holds_by_value !(bodies.structs) id member.slot.ty then
      contains_itself
    else array_of_itself
  in
  report (message span);
  { declared with member = { member with slot = Ty.mutable_ Error } }

let set_members bodies id declared =
  let members = List.map (fun { member; _ } -> member) declared in
  body_of bodies id
  |> Ty.with_members (Iarray.of_list members)
  |> set_body bodies id

(* The first body of a group that has a member with a name to report. None that
   the interface gives is, as it is not written here. *)
let break_cycle bodies group =
  let ids = List.map (fun (id, _) -> id) group |> Body_id.Set.of_list in
  let leads_back { member = { name; slot; _ }; _ } =
    Option.is_some name
    && List.exists
         (fun id -> Body_id.Set.mem id ids)
         (Ty.bodies_needed_first slot.ty)
  in
  let is_made_again id sizes asked_by =
    match sizes with
    | Another_file -> not (Body_id.Set.mem id asked_by.store.left_to_others)
    | This_file -> false
  in
  match
    List.find_opt
      (fun (_, { declared; _ }) -> List.exists leads_back declared)
      group
  with
  | None -> failwith "structs that need each other through no member"
  | Some (id, { declared; origin }) ->
      let report =
        match origin with
        | Written_body t -> report t
        | Instance_of { sizes; asked_by; _ }
          when is_made_again id sizes asked_by ->
            ignore
        | Instance_of { asked_by; _ } -> report asked_by
        | Given_body -> failwith "a given body with a member that is written"
      in
      let declared =
        List.map
          (fun member ->
            if leads_back member then without_itself bodies id ~report member
            else member)
          declared
      in
      set_members bodies id declared;
      (id, read_declared declared origin)

let pp_qualified ppf ty = Ty.pp_qualified ppf (Ty.mutable_ ty)

(* The size of a type is checked where the type is written, or at the
   application that makes it. What has a type that is too large in it is not
   reported again, so of `int[2][3]` and the `int[3]` in it only the innermost
   that is too large is. The same goes for a body, below, which is reported at
   its largest member.

   An array of an instance is only reported if the one that it is made from is
   not too large, as that has been reported. An `elem::Key` has no size there.
   One that the functor has in several places, or that two applications to the
   same argument have, is one mistake. So is one that an application makes of two
   arrays, as of `a::Key[9]` and `b::Key[9]` in `pair(big, big)`. *)
let check_array_size t { whole; element; origin } =
  let layout_of = t.store.bodies.layout_of in
  let is_too_large ty = Layout.is_too_large (layout_of ty) in
  if is_too_large whole && not (is_too_large element) then
    match origin with
    | Written span -> report t (Size_errors.too_many_elements span)
    | Made { from; used_at } ->
        let is_same other =
          Ty.agrees whole other.made
          && (Ty.agrees from other.from
             || Source.Span.equal used_at other.used_at)
        in
        if not (is_too_large from || List.exists is_same t.store.reported) then (
          report t
            (Size_errors.made_by_application pp_qualified whole
               (Elements (layout_of element))
               used_at);
          t.store.reported <-
            { made = whole; from; used_at } :: t.store.reported)

let check_body_size ({ layout_of; _ } as bodies) id { declared; origin } =
  let is_too_large ty = Layout.is_too_large (layout_of ty) in
  let largest =
    declared
    |> List.map (fun { member; span; _ } -> (layout_of member.slot.ty, span))
    |> List.fold ~init:None (fun largest (layout, span) ->
        match largest with
        | Some ((other : Layout.t), _) when Z.geq other.size layout.Layout.size
          ->
            largest
        | Some _ | None -> Some (layout, span))
  in
  match (largest, origin) with
  | Some (layout, span), Written_body t
    when is_too_large (type_of bodies id) && not (Layout.is_too_large layout) ->
      report t (Size_errors.largest_member layout span)
  | Some (layout, span), Instance_of { from; sizes = This_file; asked_by }
    when is_too_large (type_of bodies id)
         && (not (Layout.is_too_large layout))
         && not (is_too_large (type_of bodies from)) ->
      report asked_by
        (Size_errors.made_by_application pp_qualified (type_of bodies id)
           (Members layout) span)
  | ( (Some _ | None),
      ( Written_body _ | Given_body
      | Instance_of { sizes = This_file | Another_file; _ } ) ) ->
      ()

let rec has_reported_part bodies (ty : Ty.t) =
  match ty with
  | Struct id | Union id | Enum_union id ->
      Body_id.Set.mem id bodies.with_reported_part
  | Array { element; _ } ->
      has_reported_part bodies element
      || Layout.is_too_large (bodies.layout_of ty)
  | Optional ty -> has_reported_part bodies ty
  | Error -> true
  | Pointer _ | Slice _ | Function _ -> Ty.mentions_error ty
  | Integer _ | Floating _ | Bool | Void | Nullptr | Enum _ | Abstract _ ->
      false

let note_if_part_reported bodies id =
  let has_reported_member =
    Ty.members_of (body_of bodies id)
    |> Iarray.exists (fun ({ slot; _ } : Ty.member) ->
        has_reported_part bodies slot.ty)
  in
  if
    has_reported_member
    || Layout.is_too_large (bodies.layout_of (type_of bodies id))
  then bodies.with_reported_part <- Body_id.Set.add id bodies.with_reported_part

(* What can only be found once all that the body holds is known. *)
let settle bodies id read =
  check_body_size bodies id read;
  note_if_part_reported bodies id

let rec read_bodies bodies ids =
  Body_progress.read bodies.progress
    {
      read_members = read_members bodies;
      settle = settle bodies;
      break_cycle = break_cycle bodies;
    }
    ids

and read_members bodies id = function
  | Written written -> read_written bodies id written
  | Given { body; real } -> read_given bodies id body real
  | Instance instance -> read_instance bodies id instance

(* Reads the body [id] as an instance of [of_]: with the same members, and
   [substitution] applied to the type of each.

   Say [Ord] has [type Pair = struct { Key* first; Key* second; };]. For
   [Ord<Key = int>], [of_] is the [Pair] of [Ord] and [id] is a new one, which
   gets the members [int* first] and [int* second].

   The body [of_] is read before. It can be an instance too:

     module type A = Ord<Key = int>;         the `Pair` of `A` is one
     module type B = A<Item = bool>;         that of `B` is made from it *)
and read_instance bodies id { of_; substitution; used_at; sizes; asked_by } =
  ignore (read_bodies bodies [ of_ ]);
  if Option.is_some (Body_progress.waiting bodies.progress of_) then None
  else
    let body = body_of bodies of_ in
    let check ({ slot; _ } : Ty.member) =
      check_instantiated asked_by substitution ~used_at slot.ty
    in
    (match sizes with
    | This_file -> Iarray.iter check (Ty.members_of body)
    | Another_file -> ());
    let body = Ty.substitute_body substitution body in
    set_body bodies id body;
    bodies.deprecated_members <-
      Deprecated_members.instantiate id ~of_ bodies.deprecated_members;
    let declared member =
      { member; span = used_at; name_span = None; deprecated = None }
    in
    let declared = Iarray.to_list (Ty.members_of body) |> List.map declared in
    Some (read_declared declared (Instance_of { from = of_; sizes; asked_by }))

(* This file and one that it includes can apply a functor to the same argument:

     user.clm    module a = main::cell(arrays);
     main.clm    module user = #include "user";
                 module b = cell(arrays);

   Then both ask for the same instance, in any order. It is made again if this
   file is the second, so that its size is checked here, and with this file's
   [substitution] so is that of each instance in it. *)
let instantiate ?(sizes = This_file) t id ~of_ ~used_at substitution =
  let { bodies; left_to_others; _ } = t.store in
  let { structs; enums; progress; _ } = bodies in
  bodies.nodiscard <- Nodiscard_types.instantiate id ~of_ bodies.nodiscard;
  let ask left_to_others =
    t.store.left_to_others <- left_to_others;
    wait_for_members t id
      (Instance { of_; substitution; used_at; sizes; asked_by = t })
  in
  match Body_id.Map.find_opt of_ enums with
  | Some enumerators -> bodies.enums <- Body_id.Map.add id enumerators enums
  | None -> (
      let has_been_asked_for =
        Body_id.Map.mem id !structs || not (Body_progress.is_known progress id)
      in
      match sizes with
      | This_file when Body_id.Set.mem id left_to_others ->
          ask (Body_id.Set.remove id left_to_others)
      | This_file when not has_been_asked_for -> ask left_to_others
      | Another_file when not has_been_asked_for ->
          ask (Body_id.Set.add id left_to_others)
      | This_file | Another_file -> ())

let wait_for_given t structs ~real =
  Body_id.Map.iter
    (fun id body -> wait_for_members t id (Given { body; real }))
    structs

let rec type_being_read bodies id : Ty.t =
  match Body_progress.waiting bodies.progress id with
  | Some (Written { kind = Struct_body; _ }) -> Struct id
  | Some (Written { kind = Union_body; _ }) -> Union id
  | Some (Written { kind = Enum_union_body _; _ }) -> Enum_union id
  | Some (Given { body; _ }) -> type_of_body id body
  (* As its members are, those of [of_] can be being read. *)
  | Some (Instance { of_; _ }) -> type_being_read bodies of_
  | None -> type_of bodies id

let cycle_in bodies ids =
  read_bodies bodies ids
  |> Option.map (fun id -> cycle_in_members (type_being_read bodies id))

let without_size t ty =
  match incomplete t ty with
  | Some _ as diagnostic -> diagnostic
  | None -> cycle_in t.store.bodies (Ty.bodies_held ty)

let read_body bodies id =
  match cycle_in bodies [ id ] with
  | Some diagnostic -> Error diagnostic
  | None -> Ok (known_body bodies id)

type enumerator_read = Enumerator_read | Enumerator_being_read

let item_around bodies at id =
  match Body_progress.waiting bodies.progress id with
  | Some (Written ({ items; _ } as written)) ->
      Offsets.find_last_opt
        (fun start -> Source.Offset.compare start at <= 0)
        items
      |> Option.and_then (fun (_, ({ item_span; _ } as item)) ->
          if Source.Span.contains item_span at then Some (written, item)
          else None)
  | Some (Instance _ | Given _) | None -> None

let rec read_enumerator bodies ty ~at =
  let around = item_around bodies at in
  match
    Ty.find_body (fun id -> Option.is_some (around id)) ty
    |> Option.and_then Ty.body_id |> Option.and_then around
  with
  | None -> Enumerator_read
  | Some (written, item) -> (
      match read_item written item with
      | None -> Enumerator_being_read
      | Some declared ->
          let is_being_read { member; _ } =
            match read_enumerator bodies member.slot.ty ~at with
            | Enumerator_being_read -> true
            | Enumerator_read -> false
          in
          if List.exists is_being_read declared then Enumerator_being_read
          else Enumerator_read)

(* A struct of a function that holds one which is being read further out, as the
   `Both` of

     type Buf = struct { int[size()] cells; };
     constexpr int size() {
         type Both = struct { Buf one; Buf two; };
         return 1;
     }

   Each such member is reported and becomes [Error]. [ids] are the bodies that
   cannot be read. One that only holds another of them is not reported. *)
let report_unreadable t ids =
  let { bodies; _ } = t.store in
  let unreadable = Body_id.Set.of_list ids in
  let without_cycle ({ member; span; _ } as declared) =
    Ty.bodies_needed_first member.slot.ty
    |> List.filter (fun id -> not (Body_id.Set.mem id unreadable))
    |> cycle_in bodies
    |> Option.fold ~none:declared ~some:(fun diagnostic ->
        report t (diagnostic span);
        { declared with member = { member with slot = Ty.mutable_ Error } })
  in
  List.iter
    (fun id ->
      match Body_progress.members bodies.progress id with
      | Some { found = { declared; origin }; _ } ->
          let declared = List.map without_cycle declared in
          set_members bodies id declared;
          Body_progress.replace_members bodies.progress id
            (read_declared declared origin)
      | None -> failwith "a struct that needs itself outside of any function")
    ids;
  match read_bodies bodies ids with
  | None -> ()
  | Some _ -> failwith "a struct that needs itself after it was reported"

(* Reading one body can meet others, as the `Point` in
   [struct { struct { int x; }* point; }]. *)
let rec read_met t =
  match List.rev t.store.met with
  | [] -> ()
  | met ->
      t.store.met <- [];
      met
      |> List.filter (fun id ->
          Option.is_some (read_bodies t.store.bodies [ id ]))
      |> report_unreadable t;
      read_met t

(* The elements of an array in a function can be of a struct that is being read.
   The array is then checked with those of the file, when everything is known. *)
let check_array_sizes t =
  let { bodies; arrays; _ } = t.store in
  t.store.arrays <- [];
  let is_known { element; _ } =
    List.for_all
      (Body_progress.is_known bodies.progress)
      (Ty.bodies_held element)
  in
  let to_check =
    match t.place with
    | In_function _ ->
        let known, left = List.partition is_known arrays in
        bodies.arrays_left <- List.rev_append left bodies.arrays_left;
        known
    | Top_level _ ->
        let left = bodies.arrays_left in
        bodies.arrays_left <- [];
        List.rev_append left arrays
  in
  List.rev to_check |> List.iter (check_array_size t)

let finish t =
  read_met t;
  check_array_sizes t

type about_param = { qualifiers : Ty.qualifiers; alignment : Ty.alignment }

let nothing_about_param = { qualifiers = Ty.unqualified; alignment = Own }

let about_param ~named node =
  let rec written : ty -> about_param = function
    | Ty_qualified { qualifiers; ty } ->
        let about = written ty in
        {
          about with
          qualifiers = Ty.both (qualifiers_of qualifiers) about.qualifiers;
        }
    | Ty_array { elem; _ } -> written elem
    | Ty_specifier (Spec_name node) ->
        Ty_name.path node |> Option.fold ~none:nothing_about_param ~some:named
    | Ty_specifier
        ( Spec_basic _ | Spec_error _ | Spec_struct _ | Spec_enum _
        | Spec_enum_union _ | Spec_tag _ | Spec_typeof _ )
    | Ty_pointer _ | Ty_optional _ | Ty_slice _ | Ty_function _ ->
        nothing_about_param
  in
  Type.structure node |> Option.fold ~none:nothing_about_param ~some:written
