include Interface_intf.Types
open Ast
module Elaborate = Elaborate
module Annotation = Annotation
module Nodiscard_types = Nodiscard_types
module Deprecated_members = Deprecated_members
module Static_of_header = Static_of_header
module Diagnostic = Source.Diagnostic
module Diagnostics = Source.Diagnostics

let static = Value.static
let only_called = Value.only_called
let in_constant = Value.in_constant
let enumerator_being_read = Value.enumerator_being_read

let declarations ~real { values; types; realized; _ } =
  let real_values = Real_values.create realized in
  let aligned_typedefs = Aligned_typedefs.among types in
  {
    value = (fun symbol ~used_at:_ -> Symbol.Map.find_opt symbol values);
    is_type = (fun symbol -> Symbol.Map.mem symbol types);
    type_ = (fun symbol ~used_at:_ -> Symbol.Map.find_opt symbol types);
    real_value = (fun symbol -> Some (Real_values.real real_values symbol));
    aligned_typedef = Aligned_typedefs.find aligned_typedefs;
    real = Option.map (fun real ~used_at:_ -> real) real;
  }

let no_names : names =
  {
    type_of = Symbol.Map.empty;
    symbol_of = Symbol.Map.empty;
    body_of = Symbol.Body_id.Map.empty;
  }

let empty =
  {
    values = Symbol.Map.empty;
    types = Symbol.Map.empty;
    structs = Symbol.Body_id.Map.empty;
    enums = Symbol.Body_id.Map.empty;
    nodiscard = Nodiscard_types.empty;
    deprecated_members = Deprecated_members.empty;
    realized =
      {
        names = no_names;
        argument_of = Symbol.Instance_id.Map.empty;
        functors = Symbol.Application.Functor_map.empty;
        applications = Symbol.Instance_id.Map.empty;
        declare_functors = Symbol.Module_id.Set.empty;
      };
  }

let prelude target =
  let types =
    Prelude.types target
    |> List.map (fun (symbol, ty) -> (symbol, Ty.mutable_ (Integer ty)))
    |> List.to_seq |> Symbol.Map.of_seq
  in
  { empty with types }

let evaluating (slot : Ty.slot) gives : Ty.signature =
  let result : Ty.t =
    match gives with
    | Place -> Ty.pointer_to slot
    | Value -> Ty.drop_outer_restrict slot.ty
  in
  { params = Iarray.of_list []; result; is_variadic = false }

let first _ a _ = Some a

let union_names (a : names) (b : names) : names =
  {
    type_of = Symbol.Map.union first a.type_of b.type_of;
    symbol_of = Symbol.Map.union first a.symbol_of b.symbol_of;
    body_of = Symbol.Body_id.Map.union first a.body_of b.body_of;
  }

let union_realized a b =
  {
    names = union_names a.names b.names;
    argument_of =
      Symbol.Instance_id.Map.union
        (fun _ a b -> Some (if Option.is_some a then a else b))
        a.argument_of b.argument_of;
    functors = Symbol.Application.Functor_map.union first a.functors b.functors;
    applications =
      Symbol.Instance_id.Map.union first a.applications b.applications;
    declare_functors =
      Symbol.Module_id.Set.union a.declare_functors b.declare_functors;
  }

let union a b =
  {
    values = Symbol.Map.union first a.values b.values;
    types = Symbol.Map.union first a.types b.types;
    structs = Symbol.Body_id.Map.union first a.structs b.structs;
    enums = Symbol.Body_id.Map.union first a.enums b.enums;
    nodiscard = Nodiscard_types.union a.nodiscard b.nodiscard;
    deprecated_members =
      Deprecated_members.union a.deprecated_members b.deprecated_members;
    realized = union_realized a.realized b.realized;
  }

(* Diagnostics *)

let c_string = Value.c_string

let slot_of : kind -> Ty.slot = function
  | Function { signature; _ } -> Ty.mutable_ (Function signature)
  | Variable slot | Expression { slot; _ } -> slot
  | Constant constant -> Ty.mutable_ (Value.constant_type constant)

let type_differs name span ~earlier ~later =
  let earlier, _ = Ty.distinguishing_texts (slot_of earlier) (slot_of later) in
  Diagnostic.error span
    ~label:(Format.asprintf "previously declared as `%s`" earlier)
    (Format.asprintf "`%s` redeclared with a different type" name)

let not_a_type span =
  Diagnostic.error span ~label:"not a type" "expected a type"

let type_as_itself ~label span =
  Diagnostic.error span ~label "type is defined as itself"

let defined_as_itself = type_as_itself ~label:"refers to the type being defined"

let leads_back_to_itself symbol =
  type_as_itself
    ~label:
      (Format.asprintf "its `%s` leads back to itself" (Symbol.name symbol))

(* Types *)

(** What a definition is to the module's interface. *)
type role = New | Completes_abstract

(** Whose parameters the types of a base can name. *)
type parameters =
  | Of_this_file
  | Of_interface
      (** those of the `.clmi`, for the body of a functor in the `.clm`. That
          can have fewer types in them. *)

type outer = {
  application : Symbol.Application.t;
  argument_of : Symbol.Application.argument Symbol.Instance_id.Map.t;
      (** what each parameter is in it, and in those around it *)
}
(** The application of the functor around another one: `outer(int_ord)` for the
    functor `a::inner`, where `a` is made by it. *)

type instance = {
  names : Paired_names.t;  (** those of the base with those of the result *)
  given : Symbol.t list;
      (** the types of the base that it defines, and that are given all the same
      *)
  arguments : Modules.paired list;
      (** For a module that a functor makes: each parameter with its argument,
          also those of the functors around it. For what the body of a functor
          inherits from the interface: each parameter there with the one of the
          body. *)
  by_functors_of_parameters : Modules.paired list;
      (** for a module that a functor makes: see {!Modules.application} *)
  parameters : parameters;
  application : Symbol.Application.t option;
      (** the one that makes it, for a module that a functor makes *)
  outer : outer option;
  inherited_by : Modules.paired list option;
      (** for what the body of a functor inherits from its module type: that
          with what the body has, and each module in the one with that in the
          other *)
  same_bodies : Symbol.Body_id.t Symbol.Body_id.Map.t;
      (** what bodies of the base are found to be in the result *)
  used_at : Source.Span.t;
  within : Elaborate.t;
}
(** What a module type declares, with symbols and bodies of its own, but for
    those of the types that are given. *)

type definition =
  | Written of {
      name : string;
      written : type_;
      role : role;
      within : Elaborate.t;
      nodiscard : Attributes.mark option;
    }
  | Instantiated of { instance : instance; from : Symbol.t }
  | Stands_for of Symbol.t
      (** `s::Point` in the `.clm` that has `module s = shape;`, for an `s` of
          the `.clmi`: it is `shape::Point` *)
  | Given of Ty.slot
      (** by the interface or by a module that is included. It can have an
          abstract type in it that this file defines:

          {v
          stack.clmi    type Stack;  type Ref = Stack*;     Ref is an Abstract*
          stack.clm     type Stack = struct { int n; };     Ref is a Struct* now
          v} *)

(** How far the definition of a type is:

    {v
    Waiting  ------->  Being_defined  ------->  Defined
              first                    its type
              needed                   is known
    v}

    Definitions are read when they are needed and not in order, as in Clam a
    type can be used above its definition:

    {v
    type Row = Cell*;      Row waits, and needs Cell
    type Cell = int;       Cell waits
    v}

    [Row] is asked for first. While it is [Being_defined], [Cell] is asked for,
    and becomes [Defined]. Then [Row] does. After `type T = T*;`, [T] is asked
    for while it is [Being_defined], which is how a type that is defined as
    itself is found. *)
type progress = Waiting of definition | Being_defined | Defined of Ty.slot

(* A name that a module type declares, with what a module has for it. *)
type given_name = { declared : Symbol.t; given : Symbol.t }

module Given_names = Set.Make (struct
  type t = given_name

  let compare a b =
    match Symbol.compare a.declared b.declared with
    | 0 -> Symbol.compare a.given b.given
    | order -> order
end)

type functors = { made : Defined_functors.t; made_in : Elaborate.t }

type enumerator_type = {
  enum_type : Symbol.t;  (** `Door` for one in the body of a `type Door` *)
  declared_at : Source.Offset.t;  (** of the name of the enumerator *)
}
(** Where an enumerator is declared. *)

type types = {
  module_ : Modules.t;
  loaded : Modules.Loaded.t;  (** the files that the module reaches *)
  defined : Defined_modules.t;
  mutable functors : functors option;
      (** those of the interface that this file defines. It is [None] until it
          is known which ones, before any type is asked for. *)
  diagnostics : Diagnostics.t;
  given : Ty.slot Symbol.Map.t;
      (** by the interface and by the modules that are included *)
  mutable progress : progress Symbol.Map.t;
      (** of the types that the file defines, and of those of [given] that
          something has asked for *)
  mutable mismatched : Given_names.t;
      (** which names are reported to have another type than the module type
          gives them *)
  values : value Symbol.Map.t ref;  (** of the whole file *)
  known_values : value Symbol.Map.t;
      (** of the interface and of the modules that are included *)
  constants : Constant_progress.t;  (** of the whole file *)
  eval_const : eval_const;
  constant_in_type : constant_in_type;
  mutable being_read : (unit -> Integer.typed_value option) Symbol.Map.t;
      (** the enumerators of the enums whose bodies are being read, or have been
      *)
  mutable enumerator_types : enumerator_type Symbol.Map.t;
      (** the type that the file defines with the body of each enumerator in it
      *)
  declarations : Declaration_progress.t;
      (** of the functions and the variables of the whole file *)
  mutable instance_values : (Symbol.t * instance) Symbol.Map.t;
      (** the constant, function or variable of the module type that each one of
          an instance is made from: `SIZE` of `Sized` for `s::SIZE`, in a
          functor with `s : Sized` *)
  mutable own_constants : Symbol.Set.t Lazy.t;
      (** every constant and enumerator that the file declares *)
  bodies : Elaborate.bodies;
  mutable real_values : Real_values.t option;
      (** known once every module that has a module type was compared with it *)
  mutable reported_uses : Source.Span.Set.t;
      (** the names with which something is wrong, as {!report_use} says *)
  mutable paths : Named.path_looked_up list;
      (** those that were looked up, for an editor, the last first *)
}

let report_mismatches (types : types) mismatches =
  List.iter
    (fun ({ declared; given; diagnostic } : Matching.mismatch) ->
      Diagnostics.report types.diagnostics diagnostic;
      types.mismatched <- Given_names.add { declared; given } types.mismatched)
    mismatches

let set types symbol progress =
  types.progress <- Symbol.Map.add symbol progress types.progress

(* How far the definition of [symbol] is, or [None] if it has none yet. What is
   [given] waits until it is asked for. There can be far more of it than the file
   uses, so nothing goes through all of it. *)
let progress_of types symbol =
  match Symbol.Map.find_opt symbol types.progress with
  | Some _ as progress -> progress
  | None ->
      Symbol.Map.find_opt symbol types.given
      |> Option.map (fun slot -> Waiting (Given slot))

let stays_abstract symbol (slot : Ty.slot) =
  Option.exists (Symbol.equal symbol) (Ty.abstract slot.ty)

(* What a type that the functor around an applied one has is there, where [inner]
   is the application that made it, if one did, and [apply] puts another in its
   place. *)
let in_outer outer ~(owner : Symbol.Owner.t) ~inner ~apply =
  match (outer, inner, owner) with
  (* [in_application] knows what the functor is. *)
  | Some _, Some inner, _ when Symbol.Application.has_functor_of_parameter inner
    ->
      None
  | Some { application; argument_of }, Some inner, _ ->
      let argument (written : Symbol.Application.argument) =
        match written.identity with
        | Parameter instance ->
            Symbol.Instance_id.Map.find_opt instance argument_of
            |> Option.value ~default:written
        | File _ | C_headers _ | Made_by _ | Module _ -> written
      in
      let made =
        Symbol.Application.inside ~outer:application ~functor_:(Fun.const None)
          ~argument inner
      in
      if Symbol.Application.equal made inner then None else Some (apply made)
  | Some { application; _ }, None, Functor { functor_; _ }
    when Option.is_some (Symbol.Application.of_functor functor_ application) ->
      Some (apply application)
  | Some _, None, _ | None, _, _ -> None

let symbol_in_outer outer symbol =
  in_outer outer ~owner:(Symbol.owner symbol)
    ~inner:(Symbol.application symbol)
    ~apply:(Symbol.apply symbol)

let body_in_outer outer id =
  in_outer outer ~owner:(Symbol.Body_id.owner id)
    ~inner:(Symbol.Body_id.application id)
    ~apply:(Symbol.Body_id.apply id)

(* What the body of a functor has for [slot] of an argument. One that cannot be
   held by value is reported at the argument. *)
let with_size ~incomplete (slot : Ty.slot) =
  if Argument_type.has_size ~incomplete slot.ty then slot else Ty.mutable_ Error

(* Reports that [symbol] is defined as itself, through what is defined at [at] and
   through other files. This is a [~cyclic]. For a functor:

     sigs.clm     module type Makes { module make(elem : Any) : Any; }
     lib.clmi     module c : Makes;
     coll.clm     module make(elem : Any) {
                      module inside = lib::c::make(elem);
                      type Key = inside::Key;
                  }
     lib.clm      module c = coll;        the `Key` of `c::make` is itself *)
let cyclic_at types at symbol =
  Diagnostics.report types.diagnostics (leads_back_to_itself symbol at);
  Ty.mutable_ Error

(* Notes that the type [symbol], which [definition] defines as [slot], is
   `nodiscard`, if it is a type of its own and its declaration says so. The
   abstract type of an interface says it for the definition in the `.clm`, and one
   of a module type for what stays abstract in an instance. [Elaborate.instantiate]
   does the same for a struct and an enum. *)
let mark_nodiscard types symbol (slot : Ty.slot) definition =
  let mark ty = Nodiscard_types.find ty (Elaborate.nodiscard types.bodies) in
  let found =
    match definition with
    | Written { written; _ } when not (Attributes.is_own_type written) -> None
    | Written { nodiscard = Some _ as mark; _ } -> mark
    | Written { nodiscard = None; role = Completes_abstract; _ } ->
        mark (Abstract symbol)
    | Instantiated { from; _ } when stays_abstract symbol slot ->
        mark (Abstract from)
    | Written { nodiscard = None; role = New; _ }
    | Instantiated _ | Stands_for _ | Given _ ->
        None
  in
  found |> Option.iter (Elaborate.add_nodiscard types.bodies slot.ty)

(* The type that [symbol] stands for, whose definition is read now if it is
   [Waiting]. See {!progress}. If it is [Being_defined], [cyclic] is called with it.
   It leads back to itself, which the type that was asked for first may not. *)
let rec type_of types ~cyclic symbol =
  match progress_of types symbol with
  | Some (Defined slot) -> slot
  | Some (Waiting definition) ->
      set types symbol Being_defined;
      let slot = define types ~cyclic symbol definition in
      mark_nodiscard types symbol slot definition;
      set types symbol (Defined slot);
      slot
  | Some Being_defined -> cyclic symbol
  | None when Option.is_some (Symbol.application symbol) ->
      (* No file names the application: see [Defined_functors.in_application]. *)
      set types symbol (Waiting (Given (Ty.mutable_ (Abstract symbol))));
      type_of types ~cyclic symbol
  | None -> failwith "a type with no definition"

(* What the struct or enum [id] of a parameter is in the argument. With

     module type Shape { type Point = struct { int x; }; type Ref = Point*; }
     module draw(shape : Shape) { shape::Point origin; }
     module a = draw(square);

   the `Point` of `shape` is the one that is in the same place in the types of
   `square`. The type of its name is looked at first: most often it is that. If
   none has it, or it is a C struct that is only declared, the argument is another
   type, which is reported. *)
and body_of_argument types ~cyclic ~incomplete arguments id =
  let of_its_name declared =
    match
      Symbol.Body_id.name id
      |> Option.and_then (fun name -> Modules.find name declared)
    with
    | Some (Known entity) -> Some entity
    | Some (Unknown | Unusable _) | None -> None
  in
  let real_body other ({ kind; symbol; _ } : Modules.entity) =
    match (kind, Modules.symbol_in other symbol) with
    | Type, Some real ->
        Counterparts.paired_bodies
          (declared_type types ~cyclic symbol)
          (type_of types ~cyclic real)
        |> List.find_map (fun (declared, real) ->
            if
              Symbol.Body_id.equal declared id
              && Argument_type.has_size ~incomplete (Struct real)
            then Some real
            else None)
    | Type, None | (Function | Variable | Constant), _ -> None
  in
  arguments
  |> List.find_map (fun ({ declared; other; _ } : Modules.paired) ->
      if Modules.has_body declared id then
        match of_its_name declared |> Option.and_then (real_body other) with
        | Some real -> Some real
        | None -> List.find_map (real_body other) (Modules.entities declared)
      else None)

(* For [Parameter_types]: [parameters] are those of the interface, each with the
   one of the definition. *)
and parameter_types types ~cyclic ~incomplete parameters : Parameter_types.t =
  {
    loaded = types.loaded;
    pairs = parameters;
    type_of = type_of types ~cyclic;
    body_of = body_of_argument types ~cyclic ~incomplete parameters;
  }

(* Puts what this file defines in the types that its interface gave: an abstract
   type, and the types of a module. *)
and real types ~cyclic : Ty.substitution =
  let type_of = type_of types ~cyclic in
  let body id =
    match
      Option.and_then
        (fun ({ made; _ } as functors) ->
          Defined_modules.applied_body types.defined id
          |> Defined_functors.body made (in_file types ~cyclic functors))
        types.functors
    with
    | Some body -> body
    | None -> Defined_modules.body types.defined ~type_of id
  in
  { whole = Ty.by_parts; abstract = type_of; body }

(* What [Defined_functors] asks of this file. *)
and in_file types ~cyclic { made_in; made = _ } : Defined_functors.in_file =
  let incomplete = Elaborate.incomplete made_in in
  {
    type_of = type_of types ~cyclic;
    body_of_argument = body_of_argument types ~cyclic ~incomplete;
    instantiate = Elaborate.instantiate ~sizes:Another_file made_in;
    real = real types ~cyclic;
  }

and define types ~cyclic symbol = function
  | Stands_for real -> type_of types ~cyclic real
  | Given slot when stays_abstract symbol slot -> (
      let applied = Defined_modules.applied_symbol types.defined symbol in
      let made_here ({ made; _ } as functors) =
        let cyclic =
          Defined_functors.definition_of made applied
          |> Option.fold ~none:cyclic ~some:(cyclic_at types)
        in
        Defined_functors.type_of made (in_file types ~cyclic functors) applied
      in
      match Option.and_then made_here types.functors with
      | Some slot -> slot
      | None when Symbol.equal applied symbol -> slot
      | None -> type_of types ~cyclic applied)
  | Given slot -> Ty.substitute (real types ~cyclic) slot
  | Written { name; written; role = New; within; nodiscard = _ } ->
      Elaborate.definition within ~name written
  | Written { name; written; role = Completes_abstract; within; nodiscard = _ }
    ->
      Elaborate.definition_of_abstract within ~name written
  | Instantiated { instance; from } ->
      let slot =
        match instance.inherited_by with
        | Some _ -> declared_type types ~cyclic from
        | None -> type_of types ~cyclic from
      in
      if stays_abstract from slot then Ty.mutable_ (Abstract symbol)
      else
        let to_define = Paired_names.path instance.names symbol in
        Ty.substitute (substitution ?to_define types ~cyclic instance) slot

(* The type [symbol] of a module type, or of a module that the interface declares by
   one, as that says it:

     lib.clmi     module counter : { type Step = struct { int by; }; };
     lib.clm      module counter { ... }

   In `lib.clm` the `Step` of the interface is the one of the body. But the body is
   made from what the interface says, so that is what it has to be asked for. *)
and declared_type types ~cyclic symbol =
  match Defined_modules.declared_type types.defined symbol with
  | Some slot -> slot
  | None -> type_of types ~cyclic symbol

(* What to put in the types of a module type to get those of an instance of it.
   With

     module type Ord {
         type Key;
         type Pair = struct { Key* first; Key* second; };
         int compare(Pair* pair);
     }
     module type IntOrd = Ord<Key = int>;

   the type of [compare] in [IntOrd] is made from the one in [Ord], where these
   are replaced:

   - an abstract type of [Ord]: by its type in the instance, so [Key] by [int].
     One that is not given is abstract in the instance too, but another type;
   - a struct, union, enum or enum union of [Ord]: the one of the instance, so a
     [Pair] of its own. If a type is given for it, that one is put instead. The
     instance's one has no members at first, so this also asks [Elaborate] to
     make them, with this same substitution;
   - anything that is not from [Ord] stays the same.

   For `module a = cell(int_ord);`, what the body of the functor has is replaced in
   the same way, and what is of a parameter by what the argument has for it. A type
   that the body cannot hold by value, such as `void`, becomes [Error], as it is
   reported at the argument (`check_arguments`).

   For what the body of a functor inherits from the interface, the arguments are
   its own parameters, which can have other types for the same names: see
   [Parameter_types]. What they do not ask for is an [Error] too, and
   [Inherited_parts] reports it.

   The body of a functor can use the types of the one around it. For

     module outer(elem : Ord) {
         type Id = struct { elem::Key key; };
         module inner(other : Ord) { type Pair = struct { Id id; other::Key key; }; }
     }
     module a = outer(int_ord);
     module p = a::inner(int_ord);

   the `Id` in `Pair` is that of `outer(int_ord)`, which `a` has made already.

   A module can be written in the body for one of the module type:

     module type S {
         module inner : { type Pair = struct { int a; }; };
         int first(inner::Pair pair);
     }
     module m : S {
         module inner { ... }
         int first(inner::Pair pair) { return pair.a; }
     }

   The body of `m` inherits an `inner::Pair`, and that of `inner` makes its own from
   it. The `Pair` of `first` is the second one. [to_define] is the path of the
   module whose type is asked for, here `inner` for the first one, which cannot be
   made from the second.

   [cyclic] is for a type that turns out to be defined as itself. *)
and substitution ?to_define types ~cyclic
    ({
       names;
       arguments;
       by_functors_of_parameters;
       parameters;
       application;
       outer;
       inherited_by;
       same_bodies;
       used_at;
       within;
       given = _;
     } as instance) : Ty.substitution =
  let incomplete = Elaborate.incomplete within in
  let of_argument symbol =
    type_of types ~cyclic symbol |> with_size ~incomplete
  in
  let abstract symbol =
    match (Paired_names.counterpart names symbol, inherited_by) with
    | Some instantiated, None -> type_of types ~cyclic instantiated
    | Some _, Some body -> defined_by_body types ~cyclic body symbol
    | None, _ -> (
        match
          ( Modules.counterpart by_functors_of_parameters symbol,
            Modules.counterpart arguments symbol,
            symbol_in_outer outer symbol )
        with
        | Some made, _, _ -> type_of types ~cyclic made
        | None, Some argument, _ -> of_argument argument
        | None, None, Some made -> type_of types ~cyclic made
        | None, None, None -> (
            match
              in_application types ~cyclic application
                (Symbol.application symbol)
            with
            | Some ({ abstract; _ } : Ty.substitution) -> abstract symbol
            | None ->
                if Option.is_some (progress_of types symbol) then
                  type_of types ~cyclic symbol
                else Ty.mutable_ (Abstract symbol)))
  in
  let own_instance id =
    match Paired_names.with_body names id with
    | Some { other; _ } ->
        let instantiated = Modules.instance_body other id in
        if not (Symbol.Body_id.equal instantiated id) then
          Elaborate.instantiate within instantiated ~of_:id ~used_at
            (substitution ?to_define types ~cyclic instance);
        instantiated
    | None -> (
        match
          ( body_of_argument types ~cyclic ~incomplete
              (by_functors_of_parameters @ arguments)
              id,
            body_in_outer outer id )
        with
        | Some argument, _ -> argument
        | None, Some made -> made
        | None, None -> (
            match
              in_application types ~cyclic application
                (Symbol.Body_id.application id)
            with
            | Some ({ body; _ } : Ty.substitution) -> body id
            | None -> (real types ~cyclic).body id))
  in
  let modules_of_body =
    List.filter
      (fun ({ path; _ } : Modules.paired) ->
        path <> []
        && not
             (Option.exists
                (fun own -> List.equal String.equal own path)
                to_define))
      (Option.value inherited_by ~default:[])
  in
  let same_body id =
    match Symbol.Body_id.Map.find_opt id same_bodies with
    | Some _ as same -> same
    | None -> body_of_argument types ~cyclic ~incomplete modules_of_body id
  in
  let body id =
    match same_body id with
    | Some same -> same
    | None ->
        given_body types ~cyclic instance id
        |> Option.fold ~none:(own_instance id) ~some:Fun.id
  in
  let whole =
    match parameters with
    | Of_this_file -> Ty.by_parts
    | Of_interface -> (
        let of_definition =
          parameter_types types ~cyclic ~incomplete arguments
        in
        fun ty ->
          match Parameter_types.find of_definition ty with
          | Same_parts -> None
          | Type slot -> Some (with_size ~incomplete slot)
          | Missing _ -> Some (Ty.mutable_ Error))
  in
  { whole; abstract; body }

(* What a type that only the body of a functor names is in [application], where
   [inner] has made it. It matters if this file defines a functor of its interface,
   as others do not know what that makes, or if [inner] is of a functor of a
   parameter. *)
and in_application types ~cyclic application inner =
  let is_another { made; _ } inner =
    Defined_functors.makes_any made
    || Symbol.Application.has_functor_of_parameter inner
  in
  match (types.functors, application, inner) with
  | Some ({ made; _ } as functors), Some id, Some inner
    when is_another functors inner ->
      Some
        (Defined_functors.in_application made
           (in_file types ~cyclic functors)
           (Defined_modules.application types.defined id))
  | (Some _ | None), _, _ -> None

(* What the [body] of a functor defines the abstract type [symbol] of its module
   type as. If it does not, or has a function of that name, that is reported, and
   nothing is said of the type again. *)
and defined_by_body types ~cyclic body symbol =
  match Modules.counterpart body symbol with
  | Some defined when Option.is_some (progress_of types defined) ->
      type_of types ~cyclic defined
  | Some _ | None -> Ty.mutable_ Error

(* The struct that is given for the struct [id], if [id] is of a type that the
   module type defines and something is given for all the same:

     module type Shape { type Point = struct { int x; int y; }; ... }
     module type Same = Shape<Point = shape::Point>;

     Point of Shape   ->   shape::Point *)
and given_body types ~cyclic { names; given; _ } id =
  let body_of symbol = Ty.body_id (type_of types ~cyclic symbol).ty in
  given
  |> List.find_opt (fun symbol ->
      Option.exists (Symbol.Body_id.equal id) (body_of symbol))
  |> Option.and_then (Paired_names.counterpart names)
  |> Option.and_then body_of

(* The type that [path] names, where [found] is what [Modules] says of it. It
   reports a name that is not of a type, and a type that is defined as itself,
   at the path that leads back. *)
let type_found types path found =
  let unknown = Ty.mutable_ Error in
  match (found, span path) with
  | Error diagnostic, _ ->
      Diagnostics.report types.diagnostics diagnostic;
      unknown
  | Ok (Some ({ kind = Type; symbol; _ } : Modules.entity)), Some span ->
      let cyclic _ =
        Diagnostics.report types.diagnostics (defined_as_itself span);
        unknown
      in
      type_of types ~cyclic symbol
  | Ok (Some { kind = Function | Variable | Constant; _ }), Some span ->
      Diagnostics.report types.diagnostics (not_a_type span);
      unknown
  | Ok _, _ -> unknown

(* What [Modules] found for a path, which is noted for an editor. *)
let note_path types (looked_up : _ Modules.looked_up) =
  types.paths <- Named.note_path looked_up types.paths;
  looked_up.found

let named types names (_ : Elaborate.t) path =
  Modules.lookup ~loaded:types.loaded path names
  |> note_path types |> type_found types path

let tagged types names (_ : Elaborate.t) node path =
  Modules.lookup_tag ~loaded:types.loaded node names
  |> note_path types |> type_found types path

(* The module's symbol for a name that a file declares. [None] when the
   declaration has been reported. *)
let declared_symbol module_ (token : Token.t option) =
  match Option.bind token Token.name with
  | None -> None
  | Some name -> (
      match Modules.find name module_ with
      | Some (Known entity) -> Some (entity, name)
      | Some (Unknown | Unusable _) | None -> None)

(* Constants *)

let constant_value constant = { kind = Constant constant; linkage = Native }

let cycle_through_enum symbol span =
  Diagnostic.error span ~label:"needs the enum that declares it"
    (Format.asprintf "cycle detected when evaluating `%s`" (Symbol.name symbol))

let cycle_in_type symbol span =
  Diagnostic.error span ~label:"this needs the type that it is a part of"
    (Format.asprintf "cycle detected when computing the type of `%s`"
       (Symbol.name symbol))

let enumerator_not_read span =
  Diagnostic.not_implemented span
    "an enumerator of the type of a variable, used before it is read, is"

(* What the file or the modules that it includes declare a name as. *)
type found =
  | Declared of value
  | Enumerator_being_read of (unit -> Integer.typed_value option)
  | Missing_value  (** what is wrong was reported *)

(* One name in a function can be asked for several times. So what is wrong with
   it is reported once, at the first. *)
let report_use types span diagnostic =
  if not (Source.Span.Set.mem span types.reported_uses) then (
    types.reported_uses <- Source.Span.Set.add span types.reported_uses;
    Diagnostics.report types.diagnostics (diagnostic span))

(* For [~cyclic], where [used_at] names what leads back to itself. *)
let cyclic_use types ~used_at _ =
  report_use types used_at defined_as_itself;
  Ty.mutable_ Error

(* What [symbol] is declared as, where [used_at] names it. One that is not known
   yet is found on demand: the declarations of a function or a variable are
   read, a `constexpr` constant is evaluated, and the type with the body of an
   enumerator is read. *)
let rec found types symbol ~used_at =
  match Declaration_progress.read_all types.declarations symbol with
  | Read -> found_when_read types symbol ~used_at
  | Needs_itself ->
      report_use types used_at (cycle_in_type symbol);
      Missing_value

and found_when_read types symbol ~used_at =
  let being_read = Symbol.Map.find_opt symbol types.being_read in
  match
    ( Symbol.Map.find_opt symbol !(types.values),
      being_read,
      Constant_progress.find types.constants symbol )
  with
  | Some value, _, _ -> Declared value
  | None, Some value, _ -> Enumerator_being_read value
  | None, None, Some progress ->
      evaluated types symbol progress
      |> Option.fold ~none:Missing_value ~some:(fun constant ->
          Declared (constant_value constant))
  | None, None, None -> (
      match
        ( Symbol.Map.find_opt symbol types.enumerator_types,
          Symbol.Map.find_opt symbol types.instance_values,
          Symbol.Map.find_opt symbol types.known_values )
      with
      | Some enum_type, _, _ ->
          enumerator_of_type types symbol enum_type ~used_at
      | None, Some (base, instance), _ -> (
          match found types base ~used_at with
          | Declared value ->
              let cyclic = cyclic_use types ~used_at in
              Declared
                (Value.substitute (substitution types ~cyclic instance) value)
          | (Enumerator_being_read _ | Missing_value) as found -> found)
      | None, None, Some value ->
          let real = real types ~cyclic:(cyclic_use types ~used_at) in
          Declared (Value.substitute real value)
      | None, None, None ->
          if Symbol.Set.mem symbol (Lazy.force types.own_constants) then
            report_use types used_at enumerator_not_read;
          Missing_value)

(* An enumerator whose type is read now. If that type is being read, the
   enumerator is needed for it: in

     type Lengths = int[(int)A];
     type Kind = enum : Lengths { A };

   [Kind] needs [Lengths] for its underlying type, which needs [A]. For one in a
   struct, as in [type Door = struct { enum { SHUT, OPEN } state; };], only the
   member is read, as the others can need the enumerator. *)
and enumerator_of_type types symbol { enum_type; declared_at } ~used_at =
  let report_cycle () = report_use types used_at (cycle_through_enum symbol) in
  let known () =
    match
      ( Symbol.Map.find_opt symbol !(types.values),
        Symbol.Map.find_opt symbol types.being_read )
    with
    | Some value, _ -> Some (Declared value)
    | None, Some value -> Some (Enumerator_being_read value)
    | None, None -> None
  in
  match progress_of types enum_type with
  | Some Being_defined ->
      report_cycle ();
      Missing_value
  | Some (Waiting _ | Defined _) | None -> (
      let cyclic _ =
        report_cycle ();
        Ty.mutable_ Error
      in
      let { ty; _ } : Ty.slot = type_of types ~cyclic enum_type in
      match Elaborate.read_enumerator types.bodies ty ~at:declared_at with
      | Enumerator_being_read ->
          report_cycle ();
          Missing_value
      | Enumerator_read -> (
          match known () with
          | Some found -> found
          | None ->
              report_use types used_at enumerator_not_read;
              Missing_value))

(* The value of a `constexpr` constant of the file. One that is [Waiting] is
   evaluated now, and one that is [Being_evaluated] needs itself. It has no
   value then, so that the cycle is reported once. See {!Constant_progress}. *)
and evaluated types symbol : Constant_progress.progress -> constant option =
  let set = Constant_progress.set types.constants symbol in
  let cycle name =
    Diagnostics.report types.diagnostics
      (Elaborate.cycle_in_constant (Symbol.name symbol) name);
    None
  in
  function
  | Evaluated constant -> constant
  | Being_evaluated { name } ->
      set (Evaluated None);
      cycle name
  | Waiting { scope; declaration; position; initializer_; name } ->
      set (Being_evaluated { name });
      let constant =
        match Constant_progress.declared_type declaration ~position with
        | None -> cycle name
        | Some declared -> (
            let { found; diagnostics } =
              types.eval_const scope
                ~named:(named_in_constant types scope)
                ~name ~declared initializer_
            in
            Diagnostics.report_all types.diagnostics diagnostics;
            match found with
            | Evaluates_to constant -> Some constant
            | Evaluation_reported -> None
            | Needs_function_being_checked -> cycle name)
      in
      set (Evaluated constant);
      Option.iter
        (fun constant ->
          types.values :=
            Symbol.Map.add symbol (constant_value constant) !(types.values))
        constant;
      constant

(* What [path] stands for in a constant expression that is written where
   [names] are seen. [Modules] and [Resolve] report a path that names nothing. *)
and named_in_constant types names path : name_in_constant =
  match
    ( Modules.lookup ~loaded:types.loaded path names |> note_path types,
      span path )
  with
  | Ok (Some { kind = Function | Constant; symbol; _ }), Some used_at -> (
      match found types symbol ~used_at with
      | Declared value -> Value.in_constant value
      | Enumerator_being_read value -> Value.enumerator_being_read value
      | Missing_value -> Reported)
  | Ok (Some { kind = Variable; _ }), _ -> Not_constant
  | Ok (Some { kind = Type; _ }), _ -> Type_name
  | Ok (Some { kind = Function | Constant; _ }), None | Ok None, _ | Error _, _
    ->
      Reported

(* What the check of a `constexpr` function asks for while the file is read. A
   function whose type depended on whether an enum has been read would not be
   the same function each time, so an enumerator of one that is being read is a
   cycle there. *)
let on_demand types ~has_interface : declarations =
  let value symbol ~used_at =
    match found types symbol ~used_at with
    | Declared value -> Some value
    | Enumerator_being_read _ ->
        report_use types used_at (cycle_through_enum symbol);
        None
    | Missing_value -> None
  in
  let is_type symbol = Option.is_some (progress_of types symbol) in
  let type_ symbol ~used_at =
    if not (is_type symbol) then None
    else Some (type_of types ~cyclic:(cyclic_use types ~used_at) symbol)
  in
  let real_value symbol =
    match types.real_values with
    | Some real_values -> Some (Real_values.real real_values symbol)
    | None ->
        if Symbol.Map.mem symbol types.instance_values then None
        else Some symbol
  in
  let aligned_typedefs = Aligned_typedefs.among types.given in
  let real ~used_at = real types ~cyclic:(cyclic_use types ~used_at) in
  {
    value;
    is_type;
    type_;
    real_value;
    aligned_typedef = Aligned_typedefs.find aligned_typedefs;
    real = (if has_interface then Some real else None);
  }

let constant_in types names =
  types.constant_in_type names ~named:(named_in_constant types names)

let evaluate_constants types =
  Constant_progress.declared types.constants
  |> List.iter (fun symbol ->
      Constant_progress.find types.constants symbol
      |> Option.iter (fun progress -> ignore (evaluated types symbol progress)));
  Constant_progress.read_types types.constants

(* Each `constexpr` constant waits until it is needed, or until the end, as its
   initializer can name one below it. So does the type of its declaration.
   [Modules] has reported one with no value, and one with `auto` and no type. *)
let wait_for_constants types names elaborate decl =
  let wait declaration position v =
    let name = Variable.name v in
    match (name, declared_symbol names name, Variable.initializer_ v) with
    | ( Some { span; _ },
        Some ({ symbol; kind = Constant; _ }, _),
        Some initializer_ ) ->
        Constant_progress.wait types.constants symbol
          { scope = names; declaration; position; initializer_; name = span }
    | _ -> ()
  in
  Var_decl.ty decl
  |> Option.iter (fun written ->
      let variables = Var_decl.variables decl in
      let declaration =
        Constant_progress.declaration types.constants (fun () ->
            Elaborate.variables elaborate written variables |> List.map snd)
      in
      List.iteri (wait declaration) variables)

(* The type with the body of each enumerator, which is read when the value of
   the enumerator is needed. One that is declared twice has been reported, and
   the first counts. *)
let note_enumerators types names decl =
  match (declared_symbol names (Type_def.name decl), Type_def.ty decl) with
  | Some ({ symbol = enum_type; kind = Type; _ }, _), Some written ->
      Type.enumerators written
      |> List.iter (fun enumerator ->
          let name = Enumerator.name enumerator in
          match (name, declared_symbol names name) with
          | ( Some { span = { start = declared_at; _ }; _ },
              Some ({ symbol; kind = Constant; _ }, _) )
            when not (Symbol.Map.mem symbol types.enumerator_types) ->
              types.enumerator_types <-
                Symbol.Map.add symbol { enum_type; declared_at }
                  types.enumerator_types
          | _, (Some _ | None) -> ())
  | Some _, _ | None, _ -> ()

(* What the constants in the declarations of a scope need, before any is asked
   for. *)
let prepare_constants types names elaborate decls =
  decls
  |> List.iter (function
    | Decl_var decl when Var_decl.is_constexpr decl ->
        wait_for_constants types names elaborate decl
    | Decl_type decl -> note_enumerators types names decl
    | Decl_var _ | Decl_fn _ | Decl_using _ | Decl_static_assert _
    | Decl_macro _ | Decl_attr _ | Decl_module _ | Decl_module_type _
    | Decl_error _ ->
        ())

(* An abstract type of the interface that the `.clm` defines. *)
let nodiscard_agrees types (token : Token.t) symbol nodiscard =
  let declared =
    Nodiscard_types.find (Abstract symbol) (Elaborate.nodiscard types.bodies)
  in
  match (declared, nodiscard) with
  | None, Some _ ->
      Attributes.added_later (Symbol.name symbol) token.span
        ~attribute:"nodiscard" ~first:In_the_interface
      |> Diagnostics.report types.diagnostics
  | None, None | Some _, (Some _ | None) -> ()

let add_definition types within ~name ~token symbol ~nodiscard written =
  match written with
  | Some written -> (
      let wait role =
        set types symbol
          (Waiting (Written { name; written; role; within; nodiscard }))
      in
      match progress_of types symbol with
      | None -> wait New
      | Some (Defined slot | Waiting (Given slot))
        when stays_abstract symbol slot ->
          nodiscard_agrees types token symbol nodiscard;
          wait Completes_abstract
      | Some (Defined _ | Waiting _ | Being_defined) -> ())
  | None ->
      let abstract : Ty.t = Abstract symbol in
      Option.iter (Elaborate.add_nodiscard types.bodies abstract) nodiscard;
      set types symbol (Defined (Ty.mutable_ abstract))

(* An abstract type of the module's own that nothing defines has been reported, and
   so has a module that the interface declares, with the abstract types in it:

     lib.clmi    module order : Ord;
                 module s : Ord<Key = order::Key>;
     lib.clm     module s = int_ord;                 `order` is missing, and `s`
                                                     is not wrong *)
let give_up_undefined types =
  let give_up ({ symbol; _ } : Modules.entity) =
    match progress_of types symbol with
    | Some (Defined slot | Waiting (Given slot)) when stays_abstract symbol slot
      ->
        set types symbol (Defined (Ty.mutable_ Error))
    | Some (Defined _ | Waiting _ | Being_defined) | None -> ()
  in
  Modules.pair_with ~loaded:types.loaded types.module_ types.module_
  |> List.iter (fun ({ declared; _ } : Modules.paired) ->
      List.iter give_up (Modules.entities declared))

(* For [~cyclic] when no definition is being read. *)
let not_cyclic _ = failwith "a definition that is still being read"
let settled types = type_of types ~cyclic:not_cyclic

(* Reads the definitions in the file that nothing has asked for. *)
let define_waiting types =
  types.progress
  |> Symbol.Map.iter (fun symbol -> function
    | Waiting _ -> ignore (settled types symbol)
    | Being_defined | Defined _ -> ())

(* What [value] shares with C. *)
let shared_with_c = function
  | { linkage = C_symbol; kind = Function { signature; _ } } ->
      Some (Ty.Function signature)
  | { linkage = C_symbol; kind = Variable { ty; _ } } -> Some ty
  | { linkage = Native | C_header _; _ }
  | { kind = Constant _ | Expression _; _ } ->
      None

(* Why the definition of [ty] in the `.clm` is looked at. *)
let passed_in_interface declaration ty =
  let path symbol =
    Symbol.Owner.path (Symbol.owner symbol) @ [ Symbol.name symbol ]
    |> String.concat "::"
  in
  Format.asprintf "`%s` in `%s.clmi` passes `%s` to C" (path declaration)
    (Symbol.Module_id.name (Symbol.module_id declaration))
    (path ty)

(* The types that the declarations of this file define, each with its place. *)
let defined_types types =
  List.filter_map (function
    | Decl_type decl -> (
        match
          (declared_symbol types.module_ (Type_def.name decl), Type_def.ty decl)
        with
        | Some ({ symbol; kind = Type; _ }, _), Some written ->
            span written |> Option.map (fun span -> (symbol, span))
        | _ -> None)
    | Decl_fn _ | Decl_var _ | Decl_using _ | Decl_static_assert _
    | Decl_macro _ | Decl_attr _ | Decl_module _ | Decl_module_type _
    | Decl_error _ ->
        None)

(* Functions and variables *)

type state = {
  module_ : Modules.t;
  diagnostics : Diagnostics.t;
  elaborate : Elaborate.t;
  values : value Symbol.Map.t ref;  (** of the whole file *)
  inherited : Symbol.t -> used_at:Source.Span.t -> value option;
      (** what the interface says of a name that it declares, with the types
          that this file defines *)
  is_defined_later : Symbol.t -> bool;
      (** whether an abstract type is one that only the `.clm` of this `.clmi`
          defines *)
  mutable shared : Passed_to_c.t list;
      (** the types written in `extern` declarations *)
  mutable externs : (Symbol.t * Source.Span.t) list;
  params_at : Source.Span.t option list Symbol.Map.t ref;
      (** where the parameters of each name that this file declares first are,
          in the whole file. A variable has none. *)
  first_in_implementation : value Symbol.Map.t ref;
      (** the first declaration in this `.clm` of each name that its `.clmi`
          declares, which a later one in this `.clm` agrees with exactly *)
}

let report st = Diagnostics.report st.diagnostics
let report_all st = Diagnostics.report_all st.diagnostics

(* What stands for two declarations that differ, so that neither the body of the
   function nor its uses are reported for the difference again. Only the parts
   that differ become an [Error]:

     int f(int a, bool b);
     int f(int a, long b) { return a; }      int(int, _)  *)
let reconcile earlier later =
  match (earlier, later) with
  | Function ({ signature = a; _ } as earlier), Function { signature = b; _ }
    when Iarray.length a.params = Iarray.length b.params ->
      let params = Iarray.map2 Ty.reconcile a.params b.params in
      let signature =
        { a with params; result = Ty.reconcile a.result b.result }
      in
      Function { earlier with signature }
  | Variable a, Variable b -> Variable (Ty.reconcile_slots a b)
  | (Function _ | Variable _ | Constant _ | Expression _), _ -> earlier

let agree a b =
  match (a, b) with
  | Function a, Function b -> Ty.signatures_agree a.signature b.signature
  | Variable a, Variable b -> Ty.slots_agree a b
  | (Function _ | Variable _ | Constant _ | Expression _), _ ->
      failwith "declarations of two kinds with one symbol"

(* Where the first declaration of [symbol] is, if it is a function. One that
   this file does not declare first is one of the `.clmi`. *)
let first_declared st symbol : Function_declarations.first =
  match Symbol.Map.find_opt symbol !(st.params_at) with
  | Some spans -> In_this_file spans
  | None -> In_the_interface

(* As in C++, every declaration of a function is `constexpr`, or none is. The
   parameters and the attributes agree as [Function_declarations] says. *)
let declarations_agree st symbol span ~earlier ~later ~params_at =
  match (earlier, later) with
  | Function earlier, Function later ->
      Function_declarations.disagreements (Symbol.name symbol) span ~earlier
        ~first:(first_declared st symbol) ~later ~params_at
      |> report_all st
  | (Function _ | Variable _ | Constant _ | Expression _), _ -> ()

(* Whether [later], a declaration in a `.clm`, has the type that [interface]
   gives it in the `.clmi`. The `.clmi` is the module type of the `.clm`, so a
   function can need less of a caller than the `.clmi` says, and promise more
   about its result ([Ty.is_subtype]):

     int fill(int* restrict out, int n);          the `.clmi`
     int fill(int* out, int n) { ... }            fine in the `.clm` *)
let implements ~interface ~later =
  match (interface, later) with
  | Function interface, Function later ->
      Ty.is_subtype (Function later.signature) (Function interface.signature)
  | (Function _ | Variable _ | Constant _ | Expression _), _ ->
      agree interface later

let set_value st symbol value =
  st.values := Symbol.Map.add symbol value !(st.values)

(* A declaration after one that differs stands for both, as [reconcile] says. *)
let differs st symbol span ~(earlier : value) ~(later : value) =
  report st
    (type_differs (Symbol.name symbol) span ~earlier:earlier.kind
       ~later:later.kind);
  set_value st symbol { earlier with kind = reconcile earlier.kind later.kind }

(* [later] declares again a name that this file declared first, as [earlier]. *)
let redeclare st symbol span ~(earlier : value) ~(later : value) ~params_at =
  if agree earlier.kind later.kind then
    declarations_agree st symbol span ~earlier:earlier.kind ~later:later.kind
      ~params_at
  else differs st symbol span ~earlier ~later

(* [later] declares in a `.clm` a name that its `.clmi` declares as [interface].
   It has the type of the `.clmi`, by [implements], and the one of the first
   declaration in the `.clm`, exactly:

     int fill(int* restrict out, int n);          the `.clmi`

     int fill(int* out, int n);                   fine in the `.clm`
     int fill(int* restrict out, int n) { ... }   error: redeclared with a different type

   A `constexpr` function is defined in the `.clmi`, so [Modules] has reported
   [later]. *)
let implement st symbol span ~(interface : value) ~(later : value) ~params_at =
  match
    (interface.kind, Symbol.Map.find_opt symbol !(st.first_in_implementation))
  with
  | Function { constexpr = Constexpr; _ }, _ -> ()
  | _, Some earlier when not (agree earlier.kind later.kind) ->
      report st
        (type_differs (Symbol.name symbol) span ~earlier:earlier.kind
           ~later:later.kind)
  | _, (Some _ | None) ->
      st.first_in_implementation :=
        Symbol.Map.update symbol
          (fun first -> Some (Option.value first ~default:later))
          !(st.first_in_implementation);
      if implements ~interface:interface.kind ~later:later.kind then
        declarations_agree st symbol span ~earlier:interface.kind
          ~later:later.kind ~params_at
      else differs st symbol span ~earlier:interface ~later

(* What [symbol] was declared as before its declaration at [span], in this file
   or in its interface. *)
let earlier_value st symbol span =
  match Symbol.Map.find_opt symbol !(st.values) with
  | Some _ as earlier -> earlier
  | None ->
      let inherited = st.inherited symbol ~used_at:span in
      Option.iter (set_value st symbol) inherited;
      inherited

let add_symbol st symbol span value ~params_at =
  match earlier_value st symbol span with
  | None ->
      set_value st symbol value;
      st.params_at := Symbol.Map.add symbol params_at !(st.params_at)
  | Some earlier -> (
      match first_declared st symbol with
      | In_this_file _ ->
          redeclare st symbol span ~earlier ~later:value ~params_at
      | In_the_interface ->
          implement st symbol span ~interface:earlier ~later:value ~params_at)

let is_in_module_type symbol =
  match Symbol.owner symbol with
  | Module_type -> true
  | In_file _ | Module _ | Parameter _ | Functor _ | Application _ -> false

let add_extern st symbol span = function
  | { linkage = C_symbol; _ } when not (is_in_module_type symbol) ->
      st.externs <- (symbol, span) :: st.externs
  | { linkage = C_symbol | Native | C_header _; _ } -> ()

(* The name can be that of something else, as of an enumerator above:

     type Colour = enum { RED, GREEN };
     Colour GREEN(Colour c);                   declared multiple times

   [Modules] has reported it, and the first of the two counts. *)
let add st (token : Token.t option) (kind : Modules.entity_kind) value
    ~params_at =
  match (token, declared_symbol st.module_ token) with
  | Some token, Some (entity, _) when entity.kind = kind ->
      add_symbol st entity.symbol token.span value ~params_at;
      add_extern st entity.symbol token.span value
  | _ -> ()

(* [Modules] has reported an `extern` in the body of a functor, and one that
   cannot be with the other [specifiers], as in `static extern int f();`. It is
   then as any other declaration there, so that nothing more is said of it. *)
let linkage st (specifiers : Modules.Storage_classes.t) ~extern =
  match (extern, specifiers, Elaborate.owner st.elaborate) with
  | ( true,
      (Fit_together | Syntax_error),
      (In_file _ | Module _ | Module_type | Parameter _ | Application _) ) ->
      C_symbol
  | true, (Fit_together | Syntax_error), Functor _
  | true, Wrong _, _
  | false, _, _ ->
      Native

(* An abstract type is known where it is defined. So what a `.clmi` passes of its
   own is checked in the `.clm`, and what a module type does in the module that it
   is given to. *)
let has_unknown_size st ty =
  match (Elaborate.owner st.elaborate, Ty.abstract ty) with
  | (Module _ | Module_type | Parameter _ | Functor _ | Application _), _ ->
      None
  | In_file _, Some symbol when st.is_defined_later symbol -> None
  | In_file _, (Some _ | None) -> Elaborate.incomplete st.elaborate ty

(* The scopes of a file are read one after the other, and the top of the file is
   the first. A module in braces can be written before a declaration there:

     module user { extern void add(Node* node); }
     extern void remove(Node* node);  *)
let in_file_order shared =
  List.sort
    (fun (a : Passed_to_c.t) (b : Passed_to_c.t) ->
      Source.Offset.compare a.at.start b.at.start)
    shared

let share st linkage node ty use =
  match (linkage, Option.bind node span) with
  | C_symbol, Some at ->
      let incomplete = has_unknown_size st in
      st.shared <- { at; ty; use; incomplete; passed_by = None } :: st.shared
  | C_symbol, None | (Native | C_header _), _ -> ()

(* A parameter whose type is reported is left alone, as is what it says. *)
let param st decl p : Ty.t * string option =
  let ty = Elaborate.param st.elaborate p in
  (match (Fn_decl.body decl, Option.bind (Param.ty p) Type.structure) with
  | None, Some written when not (Ty.is_error ty) ->
      report_all st
        (Qualifiers_without_effect.param Declaration_without_body written)
  | Some _, (Some _ | None) | None, (Some _ | None) -> ());
  (ty, Option.bind (Param.name p) Token.name)

let result st decl =
  let written = Fn_decl.result decl in
  let result =
    Option.fold written ~none:Ty.Error ~some:(Elaborate.result st.elaborate)
  in
  (match Option.bind written Type.structure with
  | Some written when not (Ty.is_error result) ->
      report_all st (Qualifiers_without_effect.result written)
  | Some _ | None -> ());
  result

let nodiscard_without_result (name : Token.t) =
  Diagnostic.warning name.span ~label:"this returns `void`"
    "`nodiscard` has no effect on a function that returns `void`"

let function_ st decl =
  report_all st (Annotation.alignas (Fn_decl.alignas decl));
  let linkage =
    linkage st
      (Modules.Storage_classes.of_function decl)
      ~extern:(Fn_decl.is_extern decl)
  in
  let passed node ty =
    share st linkage node ty By_value;
    ty
  in
  let result = result st decl |> passed (Fn_decl.result decl) in
  let written_params = Fn_decl.params decl in
  let params, declared =
    List.map
      (fun p ->
        let ty, declared = param st decl p in
        (passed (Param.ty p) ty, declared))
      written_params
    |> List.split
  in
  let signature : Ty.signature =
    { params = Iarray.of_list params; result; is_variadic = false }
  in
  let constexpr =
    if Fn_decl.is_constexpr decl then Constexpr else Not_constexpr
  in
  let returns =
    if Attributes.is_noreturn (Fn_decl.attributes decl) then Never_returns
    else Returns
  and nodiscard =
    match
      (Attributes.nodiscard (Fn_decl.attributes decl), result, Fn_decl.name decl)
    with
    | Some _, Void, token ->
        Option.iter
          (fun token -> report st (nodiscard_without_result token))
          token;
        None
    | nodiscard, _, _ -> nodiscard
  in
  add st (Fn_decl.name decl) Function
    {
      kind =
        Function
          {
            signature;
            constexpr;
            params = Declared_in_clam declared;
            returns;
            nodiscard;
          };
      linkage;
    }
    ~params_at:(List.map Function_declarations.param_span written_params)

let module_variables st decl =
  let linkage =
    linkage st
      (Modules.Storage_classes.of_variables decl)
      ~extern:(Var_decl.is_extern decl)
  in
  let variables = Var_decl.variables decl in
  let typed =
    match Var_decl.ty decl with
    | Some written -> Elaborate.variables st.elaborate written variables
    | None -> List.map (fun v -> (v, Ty.mutable_ Error)) variables
  in
  let variable (v, (slot : Ty.slot)) =
    add st (Variable.name v) Variable
      { kind = Variable slot; linkage }
      ~params_at:[];
    slot.ty
  in
  match List.map variable typed with
  | ty :: _ -> share st linkage (Var_decl.ty decl) ty Variable
  | [] -> ()

let variables st decl =
  report_all st (Annotation.alignas (Var_decl.alignas decl));
  if not (Var_decl.is_constexpr decl) then module_variables st decl

let value_of values ~(included : t) symbol =
  match Symbol.Map.find_opt symbol !values with
  | Some value -> Some value
  | None -> Symbol.Map.find_opt symbol included.values

(* One that is declared twice has been reported, and the first counts. *)
let enumerator (types : types) names (declared : Elaborate.declared) =
  let symbol token =
    match declared_symbol names (Some token) with
    | Some ({ symbol; kind = Constant; _ }, _) -> Some symbol
    | Some _ | None -> None
  in
  match declared with
  | Being_read { token; value } ->
      symbol token
      |> Option.iter (fun symbol ->
          if not (Symbol.Map.mem symbol types.being_read) then
            types.being_read <- Symbol.Map.add symbol value types.being_read)
  | Read { token; enum; value } ->
      symbol token
      |> Option.iter (fun symbol ->
          if not (Symbol.Map.mem symbol !(types.values)) then
            types.values :=
              Symbol.Map.add symbol
                (constant_value (Enumerator { enum; value }))
                !(types.values))

(* The function or the variables that [decl] declares wait to be read: see
   {!Declaration_progress}. Anything else has no type that something could need,
   and [Modules] has reported the declarations it does not handle. *)
let wait_for_types (types : types) st decl =
  let symbol (token : Token.t option) (kind : Modules.entity_kind) =
    match declared_symbol st.module_ token with
    | Some (entity, _) when entity.kind = kind -> Some entity.symbol
    | Some _ | None -> None
  in
  let wait symbols read =
    Some (Declaration_progress.wait types.declarations symbols read)
  in
  match decl with
  | Decl_fn decl when List.is_empty (Fn_decl.type_params decl) ->
      wait
        (symbol (Fn_decl.name decl) Function |> Option.to_list)
        (fun () -> function_ st decl)
  | Decl_var decl ->
      wait
        (Var_decl.variables decl
        |> List.filter_map (fun v -> symbol (Variable.name v) Variable))
        (fun () -> variables st decl)
  | Decl_fn _ | Decl_type _ | Decl_attr _ | Decl_using _ | Decl_static_assert _
  | Decl_macro _ | Decl_module _ | Decl_module_type _ | Decl_error _ ->
      None

(* The parts of a file *)

type scope = { names : Modules.t; elaborate : Elaborate.t; decls : decl list }
(** Declarations that see the same names: those of the file, or of a module type
    in it. *)

let constants_of scopes =
  scopes
  |> List.concat_map (fun { names; _ } -> Modules.entities names)
  |> List.filter_map (fun ({ kind; symbol; _ } : Modules.entity) ->
      match kind with
      | Constant -> Some symbol
      | Function | Variable | Type -> None)
  |> Symbol.Set.of_list

type scope_to_read = {
  st : state;
  waiting : Declaration_progress.declaration list;
      (** the functions and the variables of the scope, in order *)
}

type instantiated = { instance : instance; bindings : type_binding list }

type matched = {
  result : Modules.t;
  implementation : Modules.t;
  at : Source.Span.t;
  compared_with : Mismatch.compared_with;
}
(** A module that is given a module type, which the result is an instance of. *)

type defined_functor = {
  functor_ : Defined_functors.defined;
  inherited : Modules.t option;
      (** what the body starts with, if that is from the interface *)
  path : string list;  (** as in {!type-Modules.defined_by_another} *)
  within : Modules.t option;
  is_sealed : bool;
}
(** The definition of a functor that the interface or a module type declares. *)

type written_application = {
  application : Modules.application;
  applied_by : Symbol.Application.user option;
  elaborate : Elaborate.t;
  path : string list;  (** as in {!type-defined_functor} *)
  within : Modules.t option;
}

type part =
  | Scope of scope
  | Instantiated of instantiated
  | Matched of matched
  | Defined_functor of defined_functor
  | Applied of written_application

let declared_in (functor_ : Symbol.Application.functor_) :
    Mismatch.functor_declared_in =
  match functor_.place with
  | Written_at _ -> Interface
  | Declared_in_instance _ | Declared_in_parameter _ -> Module_type

let compared_with : Modules.asked_by -> Mismatch.compared_with = function
  | Given_module_type | Functor_in_module_type | Module_in_module_type ->
      Implementation
  | Functor_in_interface | Module_in_interface -> Definition

(* The modules that the interface declares, where this file defines them. *)
let defined_modules ~loaded module_ decls =
  let defined decl =
    Modules.written_definition ~loaded decl module_
    |> Option.map
         (fun
           ({ declared; implementation; at; asked_by } : Modules.defined_module)
         ->
           {
             result = declared;
             implementation;
             at;
             compared_with = compared_with asked_by;
           })
  in
  decls
  |> List.filter_map (function
    | Decl_module decl -> defined decl
    | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_using _ | Decl_static_assert _
    | Decl_macro _ | Decl_attr _ | Decl_module_type _ | Decl_error _ ->
        None)

let types_in ~loaded ({ result; implementation; _ } : matched) =
  Modules.pair_with ~loaded result implementation
  |> List.concat_map (fun ({ declared; other; _ } : Modules.paired) ->
      Modules.entities declared
      |> List.filter_map (fun ({ kind; symbol; _ } : Modules.entity) ->
          match kind with
          | Type ->
              Modules.symbol_in other symbol
              |> Option.map (fun real -> (symbol, real))
          | Function | Variable | Constant -> None))

let define_as_real (types : types) matched =
  types_in ~loaded:types.loaded matched
  |> List.iter (fun (symbol, real) ->
      set types symbol (Waiting (Stands_for real)))

(* A type of a module that this file defines can lead back to itself through
   another file, which no definition in this one shows:

     lib.clmi     module s : { type Q; };
     shape.clm    module lib = #include "lib";
                  type Q = lib::s::Q*;
     lib.clm      module shape = #include "shape";
                  module s = shape;                 `s::Q` is an `s::Q*` *)
let check_real_types (types : types) ({ at; _ } as matched) =
  types_in ~loaded:types.loaded matched
  |> List.iter (fun (symbol, _) ->
      ignore (type_of types ~cyclic:(cyclic_at types at) symbol))

(* A `module s : Pointer = shape;` keeps to itself what `s::Q` is, so a type that
   leads back to itself through one is found only once the two are compared:

     lib.clmi     module s : { type Q; };
     shape.clm    type Q = lib::s::Q*;
     lib.clm      module s : Pointer = shape;       `s::Q` is an `s::Q*`

   A circle of several types, or through several modules, is one error. *)
let check_real_names (types : types) ({ type_of; _ } : names) matched =
  let reported = ref Symbol.Set.empty in
  let rec follow ~first ~at ~seen symbol =
    match Symbol.Map.find_opt symbol type_of with
    | None -> Ty.mutable_ (Abstract symbol)
    | Some _ when Symbol.Set.mem symbol seen ->
        if Symbol.equal symbol first && not (Symbol.Set.mem first !reported)
        then (
          reported := Symbol.Set.union seen !reported;
          Diagnostics.report types.diagnostics (leads_back_to_itself first at));
        Ty.mutable_ Error
    | Some slot ->
        let abstract = follow ~first ~at ~seen:(Symbol.Set.add symbol seen) in
        Ty.substitute { whole = Ty.by_parts; abstract; body = Fun.id } slot
  in
  matched
  |> List.iter (fun ({ at; _ } as matched) ->
      types_in ~loaded:types.loaded matched
      |> List.iter (fun (first, _) ->
          ignore (follow ~first ~at ~seen:Symbol.Set.empty first)))

let instance_of ~loaded ?(given = []) ?(arguments = [])
    ?(parameters = Of_this_file) ?inherited_by
    ({ base; result; at } : Modules.instantiated) within =
  {
    names = Modules.pair_instance ~loaded base result |> Paired_names.create;
    arguments;
    by_functors_of_parameters = [];
    parameters;
    application = None;
    outer = None;
    inherited_by;
    given;
    same_bodies = Symbol.Body_id.Map.empty;
    used_at = at;
    within;
  }

let paired_argument ~loaded ({ parameter; given; _ } : Modules.argument) =
  Modules.pair_with ~loaded parameter (Modules.Loaded.at given loaded)

(* The arguments of the applications around the functor that is applied. *)
let arguments_around around =
  Modules.applications_around around
  |> List.concat_map (fun ({ arguments; _ } : Modules.application_around) ->
      arguments)

let outer_of ~loaded around =
  match Modules.applications_around around with
  | [] -> None
  | { application_id; _ } :: _ ->
      let argument_of =
        Modules.arguments_of_parameters ~loaded (arguments_around around)
      in
      Some { application = application_id; argument_of }

(* What an application makes, in which [pairs] become the names of the result. *)
let instance_of_application ~loaded pairs within
    ({ application_id; arguments; around; by_functors_of_parameters; at; _ } :
      Modules.application) =
  {
    names = Paired_names.create pairs;
    arguments =
      List.concat_map (paired_argument ~loaded)
        (arguments @ arguments_around around);
    by_functors_of_parameters =
      Modules.pairs_at ~loaded by_functors_of_parameters;
    parameters = Of_this_file;
    application = Some application_id;
    outer = outer_of ~loaded around;
    inherited_by = None;
    given = [];
    same_bodies = Symbol.Body_id.Map.empty;
    used_at = at;
    within;
  }

(* The types that [bindings] gives though [base] defines them. The `Shape<Point
   int>` of someone who is still writing gives none. *)
let given_and_defined base bindings =
  bindings
  |> List.filter_map (fun binding ->
      match
        ( declared_symbol base (Type_binding.name binding),
          Type_binding.ty binding )
      with
      | Some ({ kind = Type; completeness = Defined; symbol; _ }, _), Some _ ->
          Some symbol
      | (Some _ | None), _ -> None)

(* For the types in a module type or a functor, which see [names]. *)
let elaborate_inside types names elaborate owner =
  Elaborate.inside elaborate owner ~constant:(constant_in types names)
    ~name:(named types names) ~tag:(tagged types names)
    ~declare:(enumerator types names)

(* The instance of something that is declared inside the base of [instance], whose
   names can be in there. *)
let with_names_inside (instance : instance) pairs =
  { instance with names = Paired_names.create ~around:instance.names pairs }

(* What `u::ints` is comes from the application that makes it, and `u` only uses
   that:

     module use(c : Collections) {
         module ints = c::sorted(int_ord);
         int size(ints::Set* set) { ... }
     }
     module u = use(coll);              `u::ints` is of `coll::sorted(int_ord)` *)
let rec made_by ~loaded application within =
  let { pairs; applied_again; _ } : Modules.application = application in
  let instance =
    instance_of_application ~loaded
      (Modules.pairs_at ~loaded pairs)
      within application
  in
  List.concat_map
    (fun application -> made_by ~loaded application within)
    applied_again
  @ made_by_given ~loaded (Modules.given_functors application) within
  @ Instantiated { instance; bindings = [] }
    :: List.concat_map
         (shown_functor ~loaded instance ~in_module:None)
         (Modules.shown_functors application)

and made_by_given ~loaded functors within =
  List.concat_map
    (fun ({ application; _ } : Modules.defined_by_another) ->
      made_by ~loaded application within)
    functors

(* `u::pick`, for a `module pick = c::sorted;` in the body, takes what `c::sorted`
   does and makes what `coll::sorted` does. [instance] is for the types that it can
   use: those of the body, and those that are around it in `c`.

   If the body names it in a module, as `a::inner`, its parameters are made in two
   steps: `m::outer::inner` is as in the module type, `a::inner` as in the body, and
   `u::a::inner` as in the application. [in_module] is for the first. *)
and shown_functor ~loaded instance ~in_module
    ({
       of_parameter;
       in_module = named;
       in_result;
       made_by = application;
       inside;
     } :
      Modules.shown_functor) =
  let path = [ in_result.functor_.name ] in
  let parameters declared (other : Modules.applicable) =
    Modules.pair_parameters ~loaded { path; declared; other }
  in
  let in_module, of_body, instances =
    match named with
    | None -> (None, of_parameter, [])
    | Some { takes; around } ->
        let of_body = { of_parameter with takes } in
        let instance =
          Option.value in_module
            ~default:
              {
                instance with
                names = Paired_names.create [];
                arguments =
                  List.concat_map (paired_argument ~loaded)
                    (arguments_around (Some around));
                by_functors_of_parameters = [];
                application = None;
                outer = outer_of ~loaded (Some around);
              }
        in
        let in_module =
          parameters of_parameter of_body |> with_names_inside instance
        in
        (Some in_module, of_body, [ in_module ])
  in
  let pairs = parameters of_body in_result in
  let within =
    pairs @ Modules.pair_with ~loaded of_parameter.makes in_result.makes
    |> with_names_inside instance
  in
  List.map
    (fun instance -> Instantiated { instance; bindings = [] })
    (instances @ [ with_names_inside instance pairs ])
  @ made_by ~loaded application instance.within
  @ Applied
      {
        application;
        applied_by = Some (Definition_of in_result.functor_);
        elaborate = instance.within;
        path;
        within = None;
      }
    :: List.concat_map (shown_functor ~loaded within ~in_module) inside

(* `module max = impl::max;` for a functor of the interface: what it declares is
   compared with what `impl::max` makes of its parameters. *)
let defined_by_another ~loaded elaborate
    ({ functor_id; path; within; is_sealed; definition; application } :
      Modules.defined_by_another) =
  let applied_by = Some (Symbol.Application.Definition_of functor_id) in
  let functor_ : Defined_functors.defined =
    { functor_id; definition; given_functors = [] }
  in
  made_by ~loaded application elaborate
  @ [
      Applied { application; applied_by; elaborate; within; path };
      Defined_functor { functor_; inherited = None; path; within; is_sealed };
    ]

(* The parts of a file, in the order they are written, but each before what it
   has inside:

     type Id = int;                       Scope: Id, Ord and Ints
     module type Ord {                    Scope: Key and compare, and around
         type Key;                               them those of the file
         int compare(Key a, Key b);
     }
     module type Ints = Ord<Key = Id>;    Instantiated: Ord, with Key = Id
     module ids : Ord = other;            Instantiated: Ord, compared with other
     module counter {                     Scope: count, and around it those of
         int count = 0;                        the file
     }
     module cell(elem : Ord) {            Instantiated: Ord, for elem
         type Cell = elem::Key*;          Scope: Cell, around it elem, and
     }                                         around that those of the file
     module a = cell(ids);                Instantiated: what cell declares
                                          Applied: ids, compared with Ord

   A type in one scope can need one of another, so all the definitions are in
   the one map of [types]. Which names a scope sees is in its [elaborate]. *)
let rec parts ?applied_by (types : types) names elaborate decls =
  let of_module_type =
    Option.fold ~none:[] ~some:(parts_of_module_type types names elaborate)
  in
  let inside = function
    | Decl_module_type decl ->
        of_module_type (Module_type_decl.module_type decl)
    | Decl_module decl -> (
        let module_type =
          Module_decl.ascription decl
          |> Option.and_then Module_ascription.module_type
        in
        match
          ( Modules.written_functor decl ~seen:names types.module_,
            Modules.written_module decl ~seen:names types.module_ )
        with
        | Some functor_, _ -> in_functor types elaborate decl functor_
        | None, Some { ascription; body } ->
            parts_of_ascription types ~seen:names elaborate decl ascription
              ~body:(Some body)
            @ parts_of_body ?applied_by types elaborate body
        | None, None ->
            of_module_type module_type
            @ applied ?applied_by types elaborate decl
            @ ascribed types elaborate decl)
    | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_using _ | Decl_static_assert _
    | Decl_macro _ | Decl_attr _ | Decl_error _ ->
        []
  in
  Scope { names; elaborate; decls } :: List.concat_map inside decls

and parts_of_body ?applied_by types elaborate
    ({ names; owner; decls } : Modules.body) =
  parts ?applied_by types names
    (elaborate_inside types names elaborate owner)
    decls

and parts_of_module_type types names elaborate = function
  | Mt_body body -> (
      match Modules.written_body body types.module_ with
      | Some contents ->
          let names = Modules.within ~around:names contents in
          let elaborate = elaborate_inside types names elaborate Module_type in
          parts types names elaborate (Mt_body.decls body)
      | None -> [])
  | Mt_with node -> (
      match Modules.written_refinement node types.module_ with
      | Some refined ->
          let bindings = Mt_with.bindings node in
          let given = given_and_defined refined.base bindings in
          let instance =
            instance_of ~loaded:types.loaded ~given refined elaborate
          in
          [ Instantiated { instance; bindings } ]
      | None -> [])
  | Mt_path _ | Mt_error _ -> []

and ascribed types elaborate decl =
  let loaded = types.loaded in
  match Modules.written_module_with_type ~loaded decl types.module_ with
  | Some (Ascribed { base; result; implementation; at }) ->
      let instance = instance_of ~loaded { base; result; at } elaborate in
      [
        Instantiated { instance; bindings = [] };
        Matched { result; implementation; at; compared_with = Implementation };
      ]
  | Some (Named_parameter _) -> []
  | Some (Declared declared) ->
      [
        Instantiated
          { instance = instance_of ~loaded declared elaborate; bindings = [] };
      ]
  | None -> []

and applied ?applied_by types elaborate decl =
  let application =
    match Module_decl.form decl with
    | Some (Module_bound (Me_apply node)) ->
        Modules.written_application node types.module_
    | Some
        ( Module_bound (Me_path _ | Me_macro _ | Me_switch _ | Me_error _)
        | Module_with_body _ | Functor_with_body _ | Functor_declared _
        | Module_declared )
    | None ->
        None
  in
  match application with
  | None -> []
  | Some application ->
      made_by ~loaded:types.loaded application elaborate
      @ [
          Applied
            { application; applied_by; elaborate; path = []; within = None };
        ]

and in_functor types elaborate decl
    ({
       parameters;
       ascription;
       seen_by_ascription;
       body;
       functor_id;
       defines;
       given_functors;
       syntax = _;
     } :
      Modules.functor_) =
  let of_parameters = Symbol.Owner.parameters_of functor_id in
  let of_definition definition =
    let inherited =
      match ascription with
      | Some (Of_interface { inherited; _ }) -> Some inherited
      | Some (Without_body _ | With_body _ | Of_declaration _) | None -> None
    in
    made_by_given ~loaded:types.loaded given_functors elaborate
    @ [
        Defined_functor
          {
            functor_ = { functor_id; definition; given_functors };
            inherited;
            path = [];
            within = None;
            is_sealed = false;
          };
      ]
  in
  List.concat_map (parameter types elaborate ~owner:of_parameters) parameters
  @ parts_of_ascription types ~seen:seen_by_ascription
      (elaborate_inside types seen_by_ascription elaborate of_parameters)
      decl ascription ~body
  @ Option.fold ~none:[]
      ~some:
        (parts_of_body ~applied_by:(Symbol.Application.Body_of functor_id) types
           elaborate)
      body
  @ Option.fold ~none:[] ~some:of_definition defines

(* The module type of a functor or of a module with a body, which sees [seen]:
   what is written in it, and its instances. *)
and parts_of_ascription types ~seen elaborate decl ascription ~body =
  let of_module_type =
    Module_decl.ascription decl
    |> Option.and_then Module_ascription.module_type
    |> Option.fold ~none:[] ~some:(parts_of_module_type types seen elaborate)
  in
  let body = Option.map (fun ({ names; _ } : Modules.body) -> names) body in
  of_module_type
  @ Option.fold ~none:[]
      ~some:(instances_of_ascription ~loaded:types.loaded elaborate ~body)
      ascription

(* The module type of a parameter sees the parameters before it. *)
and parameter types elaborate ~owner
    ({ syntax; module_type; seen } : Modules.parameter) =
  let elaborate = elaborate_inside types seen elaborate owner in
  let instance = instance_of ~loaded:types.loaded module_type elaborate in
  Option.fold ~none:[]
    ~some:(parts_of_module_type types seen elaborate)
    (Functor_param.module_type syntax)
  @ [ Instantiated { instance; bindings = [] } ]

(* For `module cell(elem : Ord) : CellOf<Key = elem::Key> { ... }`, there are two
   instances of the module type: what the body inherits, and what a user of the
   functor sees, which is compared with the [body]. So it is for a module with a
   body, `module counter : S { ... }`. If only the interface has a
   module type, the first is an instance of that, and [Defined_functor] is for the
   second. *)
and instances_of_ascription ~loaded elaborate ~body
    (ascription : Modules.ascription) =
  let instantiated ?arguments ?parameters ?inherited_by base result at =
    let instance =
      instance_of ~loaded ?arguments ?parameters ?inherited_by
        { base; result; at } elaborate
    in
    Instantiated { instance; bindings = [] }
  in
  let for_body ?arguments ?parameters base inherited at =
    let inherited_by =
      Option.map (fun body -> Modules.pair_with ~loaded base body) body
    in
    instantiated ?arguments ?parameters ?inherited_by base inherited at
  in
  let compared result at =
    Option.fold ~none:[]
      ~some:(fun implementation ->
        [
          Matched { result; implementation; at; compared_with = Implementation };
        ])
      body
  in
  match ascription with
  | Without_body { base; result; at } -> [ instantiated base result at ]
  | With_body { base; inherited; result; at } ->
      let visible result = instantiated base result at :: compared result at in
      for_body base inherited at :: Option.fold ~none:[] ~some:visible result
  | Of_declaration { declared; inherited; at } ->
      [ for_body declared inherited at ]
  | Of_interface { declared; inherited; arguments; at } ->
      let arguments = List.concat_map (paired_argument ~loaded) arguments in
      [ for_body ~arguments ~parameters:Of_interface declared inherited at ]

(* A type that is declared twice has been reported, and the first definition
   counts. If the first declaration has none, nothing is known of the type, so that
   nothing more is said of it:

     module type S {
         type Key;
         type Key = long;
     }

   A `type Key = long;` in a `.clm` defines the one of the interface, and is the
   first there. *)
let add_definitions (types : types) { names; elaborate; decls } =
  let add declared decl =
    let token = Type_def.name decl in
    match (token, declared_symbol names token) with
    | Some token, Some ({ symbol; kind = Type; _ }, name) -> (
        let written = Type_def.ty decl in
        match Symbol.Map.find_opt symbol declared with
        | None ->
            add_definition types elaborate ~name ~token symbol written
              ~nodiscard:(Attributes.nodiscard (Type_def.attributes decl));
            Symbol.Map.add symbol written declared
        | Some None ->
            set types symbol (Defined (Ty.mutable_ Error));
            declared
        | Some (Some _) -> declared)
    | (Some _ | None), (Some _ | None) -> declared
  in
  decls
  |> List.filter_map (function
    | Decl_type decl -> Some decl
    | Decl_fn _ | Decl_var _ | Decl_static_assert _ | Decl_macro _ | Decl_attr _
    | Decl_using _ | Decl_module _ | Decl_module_type _ | Decl_error _ ->
        None)
  |> List.fold ~init:Symbol.Map.empty add
  |> ignore

(* The first that a refinement gives a type counts. *)
let given_types bindings =
  bindings
  |> List.fold ~init:String.Map.empty (fun given binding ->
      match
        ( Option.and_then Token.name (Type_binding.name binding),
          Type_binding.ty binding )
      with
      | Some name, Some written when not (String.Map.mem name given) ->
          String.Map.add name written given
      | _ -> given)

(* The instances of the module types in the base, which can use its types:

     module type Outer { type T; module type In { T* get(); } }
     module x : Outer = a;

   `x::In` is an instance of the `In` of `Outer`, with the `T` of `x`. So are the
   parameters and the result of `x::f`, for a functor `f` that `Outer` declares.

   An application makes no functor of its own. The `a::inner` of a `module a =
   x::outer(int_ord);` is the `inner` that `x::outer` declares. *)
let module_types_of ~loaded (instance : instance) =
  let pairs = Paired_names.pairs instance.names in
  let is_another ({ declared; other; _ } : Modules.paired_functor) =
    not (Symbol.Application.equal_functors declared.functor_ other.functor_)
  in
  Modules.pair_module_types ~loaded pairs
  @ (List.concat_map (Modules.paired_functors ~loaded) pairs
    |> List.filter is_another
    |> List.map (Modules.pair_functor ~loaded))
  |> List.map (with_names_inside instance)

(* Two applications of a functor to the same argument make the same types. What
   is wrong with one is reported at the first. *)
let is_instantiated types symbol =
  match progress_of types symbol with
  | Some (Waiting (Instantiated _)) -> true
  | Some (Waiting (Written _ | Stands_for _ | Given _))
  | Some (Being_defined | Defined _)
  | None ->
      false

(* Has a definition wait for each type of an instance. For `Ord<Key = Id>`,
   where [Ord] has the types [Key] and [Pair]:

     Key     is abstract in Ord and given here      Written: `Id`
     Pair    is defined in Ord                      Instantiated from that Pair

   An abstract type that is not given is [Instantiated] too, and stays
   abstract. What is given is for the names of the module type itself, and not
   for those of a module in it. *)
let rec add_instance (types : types) { instance; bindings } =
  let given = given_types bindings in
  let definition ~path ({ completeness; symbol; _ } : Modules.entity) =
    let name = Symbol.name symbol in
    match (path, completeness, String.Map.find_opt name given) with
    | [], Needs_definition, Some written ->
        let role = Completes_abstract in
        Written
          { name; written; role; within = instance.within; nodiscard = None }
    | [], (Defined | Extern), Some written ->
        Written
          {
            name;
            written;
            role = New;
            within = instance.within;
            nodiscard = None;
          }
    | [], (Needs_definition | Defined | Extern), None | _ :: _, _, _ ->
        Instantiated { instance; from = symbol }
  in
  Paired_names.pairs instance.names
  |> List.iter (fun ({ path; declared; other } : Modules.paired) ->
      Modules.entities declared
      |> List.iter (fun ({ kind; symbol; _ } as entity : Modules.entity) ->
          match (kind, Modules.symbol_in other symbol) with
          | Type, Some instantiated ->
              (* Some types are the same in an instance, as they are defined outside:
                 those of `again` in a parameter with `module o = x; module again =
                 o;`, and in an application of a functor those of a `module fixed =
                 cell(int_ord);` in its body. *)
              let is_same = Symbol.equal symbol instantiated in
              if not (is_same || is_instantiated types instantiated) then
                set types instantiated (Waiting (definition ~path entity))
          | (Constant | Function | Variable), Some instantiated
            when not (Symbol.equal symbol instantiated) ->
              types.instance_values <-
                Symbol.Map.add instantiated (symbol, instance)
                  types.instance_values
          | (Constant | Function | Variable), Some _
          | (Type | Constant | Function | Variable), None ->
              ()));
  module_types_of ~loaded:types.loaded instance
  |> List.iter (fun instance -> add_instance types { instance; bindings = [] })

(* Gives each function, variable and enumerator of an instance the type of the
   one in the module type that it is made from, with the types of the instance
   in it. That one can be of another module, and is then in [included]. *)
let rec add_instance_values (types : types) values ~included instance =
  let substitution = substitution types ~cyclic:not_cyclic instance in
  let add symbol instantiated =
    value_of values ~included symbol
    |> Option.iter (fun value ->
        values :=
          Symbol.Map.add instantiated
            (Value.substitute substitution value)
            !values)
  in
  Paired_names.pairs instance.names
  |> List.iter (fun ({ declared; other; _ } : Modules.paired) ->
      Modules.entities declared
      |> List.iter (fun ({ symbol; _ } : Modules.entity) ->
          Option.iter (add symbol) (Modules.symbol_in other symbol)));
  module_types_of ~loaded:types.loaded instance
  |> List.iter (add_instance_values types values ~included)

(* That no array is too large in an instance. For an application of

     module many(elem : Any) : S { ... }

   that is what `S` has. What else the body has is only in the code of the
   application, where the driver looks for it. *)
let rec check_sizes (types : types) values ~included (instance : instance) =
  let check =
    Elaborate.check_instantiated instance.within
      (substitution types ~cyclic:not_cyclic instance)
      ~used_at:instance.used_at
  in
  let type_of ({ kind; symbol; _ } : Modules.entity) =
    match kind with
    | Type -> Some (settled types symbol).ty
    | Function | Variable | Constant ->
        value_of values ~included symbol |> Option.and_then Value.ty
  in
  Paired_names.pairs instance.names
  |> List.iter (fun ({ declared; _ } : Modules.paired) ->
      Modules.entities declared
      |> List.iter (fun entity -> Option.iter check (type_of entity)));
  module_types_of ~loaded:types.loaded instance
  |> List.iter (check_sizes types values ~included)

(* That each type which is given for one that the module type defines has the same
   definition. *)
let match_given (types : types) known { instance; _ } =
  match instance.given with
  | [] -> instance
  | _ :: _ ->
      let same_bodies, mismatches =
        Matching.given_types known ~at:instance.used_at
          (Paired_names.pairs instance.names)
      in
      report_mismatches types mismatches;
      { instance with same_bodies }

let substitute_names (substitution : Ty.substitution) (names : names) : names =
  {
    names with
    type_of = Symbol.Map.map (Ty.substitute substitution) names.type_of;
    body_of = Symbol.Body_id.Map.map substitution.body names.body_of;
  }

let rec substitute_application substitution
    ({ arguments; functors; _ } as application : application) =
  {
    application with
    arguments = substitute_names substitution arguments;
    functors = substitute_functors substitution functors;
  }

and substitute_functors substitution =
  Symbol.Application.Functor_map.map (fun { makes; application } ->
      {
        makes = substitute_names substitution makes;
        application = substitute_application substitution application;
      })

let substitute_realized substitution
    ({ names; argument_of = _; functors; applications; declare_functors = _ } as
     realized) =
  {
    realized with
    names = substitute_names substitution names;
    functors = substitute_functors substitution functors;
    applications =
      Symbol.Instance_id.Map.map
        (substitute_application substitution)
        applications;
  }

(* What the included modules declare, as the file knows it. One of them can use
   the interface of this file, and an abstract type of that is defined here. *)
let substitute_all (substitution : Ty.substitution) (t : t) : t =
  {
    values = Symbol.Map.map (Value.substitute substitution) t.values;
    types = Symbol.Map.map (Ty.substitute substitution) t.types;
    structs = Symbol.Body_id.Map.map (Ty.substitute_body substitution) t.structs;
    enums = t.enums;
    nodiscard = t.nodiscard;
    deprecated_members = t.deprecated_members;
    realized = substitute_realized substitution t.realized;
  }

type known_inside = {
  known : Matching.known;
  inside : Matching.known Symbol.Instance_id.Map.t;
      (** and what is known in each module that has a module type *)
}

let known_within within { known; inside } =
  within
  |> Option.and_then Modules.instance_id
  |> Option.and_then (fun id -> Symbol.Instance_id.Map.find_opt id inside)
  |> Option.value ~default:known

(* [known], with what is known of the types in [module_]. *)
let know_inside module_ known_there ({ inside; _ } as known) =
  match Modules.instance_id module_ with
  | Some id ->
      { known with inside = Symbol.Instance_id.Map.add id known_there inside }
  | None -> known

(* Who uses a module through a module type sees what that says, and would not know
   that a name of the module is deprecated. *)
let report_hidden_deprecations (types : types) ~at pairs =
  Modules.hidden_deprecations pairs
  |> List.map (Modules.hides_deprecated at)
  |> Diagnostics.report_all types.diagnostics

(* That each module is what its module type says, and what of it is which. Where a
   module type declares a functor,

     module type Holds {
         type Id;
         module keep(elem : Any) : { Id* id(); };
     }
     module c : Holds = impl;

   `c::keep` is compared with `impl::keep` for the `Id` of `impl`, though it is
   abstract for all others. *)
let match_all (types : types) known matched =
  matched
  |> List.fold
       ~init:(no_names, { known; inside = Symbol.Instance_id.Map.empty })
       (fun (names, ({ known; _ } as all_known))
            { result; implementation; at; compared_with }
          ->
         let found, mismatches =
           Matching.run known ~at ~compared_with ~result ~implementation
         in
         report_mismatches types mismatches;
         report_hidden_deprecations types ~at
           (Modules.pair_with ~loaded:types.loaded result implementation);
         ( union_names found names,
           know_inside result (Matching.known_with found known) all_known ))

(* The arguments of an application. An abstract type in the module type of a
   parameter is one that the body of the functor holds and assigns by value. With
   `module again = order;` in the module type, `again::Key` is `order::Key`, and
   is reported once. *)
let check_arguments (types : types) (known : Matching.known) ~is_assignable
    ~incomplete ~compared_with ~path arguments =
  let given_type at (({ kind; symbol; _ } : Modules.entity), real) =
    match kind with
    | Type when stays_abstract symbol (settled types symbol) ->
        Argument_type.check known.structs ~is_assignable ~incomplete ~at
          ~name:(Symbol.name symbol) (known.found.type_of real)
    | Type | Function | Variable | Constant -> None
  in
  let given_types ({ at; _ } as argument : Modules.argument) =
    let add_type other checked (entity : Modules.entity) =
      match Modules.symbol_in other entity.symbol with
      | Some real when not (Symbol.Map.mem entity.symbol checked) ->
          Symbol.Map.add entity.symbol (given_type at (entity, real)) checked
      | Some _ | None -> checked
    in
    paired_argument ~loaded:types.loaded argument
    |> List.fold ~init:Symbol.Map.empty
         (fun checked ({ declared; other; _ } : Modules.paired) ->
           Modules.entities declared |> List.fold ~init:checked (add_type other))
    |> Symbol.Map.bindings
    |> List.filter_map (fun (_, diagnostic) -> diagnostic)
  in
  let names, mismatches =
    Matching.arguments ~compared_with ~path known arguments
  in
  report_mismatches types mismatches;
  List.iter
    (fun ({ at; _ } as argument : Modules.argument) ->
      report_hidden_deprecations types ~at
        (paired_argument ~loaded:types.loaded argument))
    arguments;
  Diagnostics.report_all types.diagnostics
    (List.concat_map given_types arguments);
  names

(* That the definition of a functor is right for what the interface says of it:

     coll.clmi   module cell(elem : Ord) : CellOf<Key = elem::Key>;
     coll.clm    module cell(e : Any) { ... }

   `elem` has to be right as an argument for `e`, and what the functor makes of it
   has to be a `CellOf<Key = elem::Key>`. It gives what each name of the interface
   is in the definition, and what each of `e` is in `elem`.

   A functor that `cell` declares in what it makes is compared after it, with what
   is known now. *)
let check_functor (types : types) all_known ~is_assignable ~incomplete
    {
      functor_ = { definition; functor_id; given_functors = _ };
      inherited;
      path;
      within;
      is_sealed = _;
    } =
  let known : Matching.known = known_within within all_known in
  let parameters =
    check_arguments types known ~is_assignable ~incomplete
      ~compared_with:(Parameter_declared_in (declared_in functor_id))
      ~path definition.arguments
  in
  let compared_with : Mismatch.compared_with =
    match (within, declared_in functor_id) with
    | None, Interface -> Definition
    | Some _, _ | None, Module_type -> Implementation
  in
  let names, mismatches =
    Matching.functor_definition ~compared_with ~path known ~parameters
      definition
  in
  let known_parts : Inherited_parts.known =
    {
      loaded = types.loaded;
      type_of = known.wanted.type_of;
      value = known.wanted.value;
      structs = known.structs;
      types_of_definition = parameter_types types ~cyclic:not_cyclic ~incomplete;
    }
  in
  let not_inherited =
    Option.fold ~none:[]
      ~some:(fun inherited ->
        Inherited_parts.check known_parts ~inherited definition)
      inherited
  in
  report_mismatches types mismatches;
  Diagnostics.report_all types.diagnostics not_inherited;
  let names = union_names names parameters in
  ( names,
    know_inside definition.declared (Matching.known_with names known) all_known
  )

(* Each function and variable that the module type of one of [pairs] names, if the
   module has something for it that each C file has its own of. [real_values] says
   what the variable of a module like `module s : Counts = h;` is. *)
let statics_of_headers types (known : Matching.known) real_values pairs ~user =
  let is_mismatched declared given =
    Given_names.mem { declared; given } types.mismatched
  in
  let in_pair ({ path; declared; other } : Modules.paired) =
    Modules.entities declared
    |> List.filter_map (fun ({ kind; symbol; _ } : Modules.entity) ->
        match kind with
        | Function | Variable ->
            Modules.symbol_in other symbol
            |> Option.and_then (fun given ->
                if is_mismatched symbol given then None
                else
                  let real = Real_values.real real_values given in
                  known.found.value real
                  |> Option.and_then Value.static
                  |> Option.and_then
                       (Static_of_header.other_copy user ~path
                          ~name:(Symbol.name symbol) real))
        | Type | Constant -> None)
  in
  List.concat_map in_pair pairs

(* Reports what a functor would have another copy of than this module: something
   of an argument, or of what a functor in the argument makes. *)
let check_static_arguments (types : types) known real_values
    ({ arguments; _ } as application : Modules.application) =
  let check at pairs =
    statics_of_headers types known real_values pairs ~user:Functors
    |> List.iter (fun variable ->
        Static_of_header.in_argument variable at
        |> Diagnostics.report types.diagnostics)
  in
  List.iter
    (fun ({ at; _ } as argument : Modules.argument) ->
      paired_argument ~loaded:types.loaded argument |> check at)
    arguments;
  Modules.given_functors application
  |> List.iter
       (fun
         ({ definition = { declared; shown; at; _ }; _ } :
           Modules.defined_by_another)
       -> Modules.pair_with ~loaded:types.loaded declared shown |> check at)

(* Whether the interface declares the functor, itself or in a module. The other
   functors with a declaration are in a module that has a module type in this file.
   One with a body there is not [within] any module. *)
let is_of_interface { functor_ = { functor_id; _ }; within; is_sealed; _ } =
  match (declared_in functor_id, within) with
  | Interface, _ -> true
  | Module_type, Some _ -> not is_sealed
  | Module_type, None -> false

(* Reports what the users of the interface would have another copy of than this
   file, in the modules that it declares and in what its functors make. *)
let check_static_definitions (types : types) known real_values decls ~defined
    ~defined_functors =
  let check in_definition at pairs =
    statics_of_headers types known real_values pairs
      ~user:Files_that_include_this_one
    |> List.iter (fun ({ path; _ } as static : Static_of_header.t) ->
        let { Type_places.at; path } = Type_places.in_braces decls ~at ~path in
        in_definition { static with path } at
        |> Diagnostics.report types.diagnostics)
  in
  List.iter
    (fun { result; implementation; at; _ } ->
      Modules.pair_with ~loaded:types.loaded result implementation
      |> check Static_of_header.in_module at)
    defined;
  List.iter
    (fun ({ functor_ = { definition = { declared; shown; at; _ }; _ }; _ } as
          defined) ->
      if is_of_interface defined then
        Modules.pair_with ~loaded:types.loaded declared shown
        |> check Static_of_header.in_functor at)
    defined_functors

(* Each function and variable that the functor shows, with the one that the
   application makes for it. *)
let made_values ~result pairs =
  let in_pair ({ declared; other; _ } : Modules.paired) =
    Modules.entities declared
    |> List.filter_map (fun ({ symbol; kind; _ } : Modules.entity) ->
        match kind with
        | Function | Variable ->
            Modules.symbol_in other symbol
            |> Option.and_then (fun made ->
                if Modules.is_made_with result made then Some (symbol, made)
                else None)
        | Type | Constant -> None)
  in
  List.concat_map in_pair pairs |> Symbol.Map.of_list

let abstract_types types pairs =
  let in_pair ({ declared; _ } : Modules.paired) =
    Modules.entities declared
    |> List.filter_map (fun ({ symbol; kind; _ } : Modules.entity) ->
        match kind with
        | Type when stays_abstract symbol (settled types symbol) -> Some symbol
        | Type | Function | Variable | Constant -> None)
  in
  List.concat_map in_pair pairs

(* The module types of the parameters can have types of the functors around this
   one. *)
let with_types_around (types : types) ({ wanted; _ } as known : Matching.known)
    within (application : Modules.application) : Matching.known =
  match outer_of ~loaded:types.loaded application.around with
  | None -> known
  | Some _ ->
      let around =
        instance_of_application ~loaded:types.loaded [] within
          { application with arguments = [] }
        |> substitution types ~cyclic:not_cyclic
      in
      {
        known with
        wanted =
          {
            type_of =
              (fun symbol -> Ty.substitute around (wanted.type_of symbol));
            value =
              (fun symbol ->
                wanted.value symbol |> Option.map (Value.substitute around));
          };
      }

(* The application, each that the functors of its arguments make in it, and
   those that say what these functors are. *)
let rec made_with ({ applied_again; _ } as application : Modules.application) =
  (application :: List.concat_map made_with applied_again)
  @ made_with_given (Modules.given_functors application)

and made_with_given functors =
  List.concat_map
    (fun ({ application; _ } : Modules.defined_by_another) ->
      made_with application)
    functors

(* What the parameters of an application are compared with, for the errors. *)
let compared_with_parameters :
    Symbol.Application.user option -> Mismatch.compared_with = function
  | None | Some (Body_of _) -> Implementation
  | Some (Definition_of functor_) ->
      Parameter_declared_in (declared_in functor_)

(* What an application is for `Mono`, with each argument compared with the module
   type of its parameter.

   [in_parameters] is for a functor that an argument has, as an application of
   that to its own parameters. More is known where it is compared than what stands
   in the result:

     module type Holds {
         type Id;
         module keep(elem : Any) : { Id* id(); };
     }
     module use(c : Holds) { ... }
     module u = use(impl);

   `impl::keep` is compared for the `Id` of `impl`. But what `impl::keep(elem)`
   has stays in terms of the `Id` of `c`, as it is the same in every `use(m)`
   where `m::keep` is `impl::keep`. *)
let rec applied types known ?in_parameters ~is_assignable ~incomplete
    {
      application =
        { application_id; result; pairs; shown; at; arguments = given; _ } as
        application;
      applied_by;
      elaborate;
      path;
      within;
    } : application =
  let known =
    with_types_around types (known_within within known) elaborate application
  in
  let compared_with = compared_with_parameters applied_by in
  let names =
    check_arguments types known ~is_assignable ~incomplete ~compared_with ~path
      given
  in
  let arguments =
    match in_parameters with
    | None -> names
    | Some known ->
        let names, _ = Matching.arguments ~compared_with ~path known given in
        names
  in
  let functors =
    let in_parameters = Option.value in_parameters ~default:known in
    Modules.given_functors application
    |> functors_given types
         (Matching.known_with names known)
         ~in_parameters ~is_assignable ~incomplete ~elaborate
  in
  match Modules.instance_id result with
  | None -> failwith "an application that makes no instance"
  | Some instance_id ->
      {
        instance_id;
        application_id;
        owner = Modules.owner result;
        at;
        applied_by;
        functor_in =
          (match Modules.applications_around application.around with
          | { made; _ } :: _ -> Some made
          | [] -> None);
        arguments;
        argument_of = Modules.arguments_of_parameters ~loaded:types.loaded given;
        made = made_values ~result (Modules.pairs_at ~loaded:types.loaded shown);
        abstract_types =
          abstract_types types (Modules.pairs_at ~loaded:types.loaded pairs);
        functors;
      }

and functors_given types known ~in_parameters ~is_assignable ~incomplete
    ~elaborate functors =
  let only known = { known; inside = Symbol.Instance_id.Map.empty } in
  let given, _, _ =
    List.fold
      ~init:
        (Symbol.Application.Functor_map.empty, only known, only in_parameters)
      (fun (given, known, in_parameters)
           ({ functor_id; _ } as definition : Modules.defined_by_another) ->
        let functor_, known, in_parameters =
          given_functor types known ~in_parameters ~is_assignable ~incomplete
            ~elaborate definition
        in
        ( Symbol.Application.Functor_map.add functor_id functor_ given,
          known,
          in_parameters ))
      functors
  in
  given

(* It also gives [known] and [in_parameters] with what a functor can use that is in
   what this one makes. *)
and given_functor types all_known ~in_parameters ~is_assignable ~incomplete
    ~elaborate
    ({ functor_id; path; definition; application; within; is_sealed = _ } :
      Modules.defined_by_another) =
  let known = known_within within all_known
  and known_in_parameters = known_within within in_parameters in
  let compare_made known =
    Matching.functor_definition ~compared_with:Implementation ~path known
      ~parameters:no_names definition
  in
  let found, wrong = compare_made known in
  report_mismatches types wrong;
  let makes, _ = compare_made known_in_parameters in
  let know names known =
    know_inside definition.declared (Matching.known_with names known)
  in
  let application =
    applied types
      { known; inside = Symbol.Instance_id.Map.empty }
      ~in_parameters:known_in_parameters ~is_assignable ~incomplete
      {
        application;
        applied_by = Some (Definition_of functor_id);
        elaborate;
        path;
        within = None;
      }
  in
  ( { makes; application },
    know found known all_known,
    know makes known_in_parameters in_parameters )

(* Adds what the types that another file made with a module of this file's interface
   are here:

     lib.clmi     module s : Ord;
     user.clm     module a = cell(lib::s);         the Cell of cell(lib::s)
     lib.clm      module user = #include "user";
                  module s = int_ord;              is that of cell(int_ord) *)
let with_real_applications defined (t : t) : t =
  let symbol_of = Defined_modules.applied_symbol defined in
  let body_of = Defined_modules.applied_body defined in
  let add_type symbol (slot : Ty.slot) types =
    let real = symbol_of symbol in
    let slot =
      if stays_abstract symbol slot then Ty.mutable_ (Abstract real) else slot
    in
    if Symbol.equal real symbol then types else Symbol.Map.add real slot types
  in
  let add_body id body bodies =
    let real = body_of id in
    if Symbol.Body_id.equal real id then bodies
    else Symbol.Body_id.Map.add real body bodies
  in
  let add_real symbol slot types =
    Symbol.Map.add (symbol_of symbol) slot types
  in
  let ({ names; _ } : realized) = t.realized in
  {
    t with
    types = Symbol.Map.fold add_type t.types t.types;
    structs = Symbol.Body_id.Map.fold add_body t.structs t.structs;
    enums = Symbol.Body_id.Map.fold add_body t.enums t.enums;
    realized =
      {
        t.realized with
        names =
          {
            names with
            type_of = Symbol.Map.fold add_real names.type_of names.type_of;
            body_of =
              Symbol.Body_id.Map.fold add_body names.body_of names.body_of;
          };
      };
  }

(* The modules that the interface [decls] only declares, also those in them. *)
let declared_modules ~loaded module_ decls =
  let declared decl =
    match Modules.written_module_with_type ~loaded decl module_ with
    | Some (Declared { result; _ }) ->
        Modules.pair_with ~loaded result result
        |> List.map (fun ({ declared; _ } : Modules.paired) -> declared)
    | Some (Ascribed _ | Named_parameter _) | None -> []
  in
  List.concat_map
    (function
      | Decl_module decl -> declared decl
      | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_using _
      | Decl_static_assert _ | Decl_macro _ | Decl_attr _ | Decl_module_type _
      | Decl_error _ ->
          [])
    decls

(* Whether [decls], of a `.clmi`, leave it to the `.clm` to say what an abstract
   type is. Those of a `module s : Has = impl;` stay hidden in the `.clm` too. *)
let is_defined_in_implementation ~loaded module_ decls =
  let in_modules =
    declared_modules ~loaded module_ decls
    |> List.concat_map Modules.entities
    |> List.map (fun ({ symbol; _ } : Modules.entity) -> symbol)
    |> Symbol.Set.of_list
  in
  fun symbol ->
    match Symbol.owner symbol with
    | In_file _ ->
        Symbol.Module_id.equal (Symbol.module_id symbol) (Modules.id module_)
    | Module _ | Module_type | Parameter _ | Functor _ | Application _ ->
        Symbol.Set.mem symbol in_modules

(* What the file defines the abstract types of its interface as. *)
let completed_types types module_id (declared : t) =
  declared.types
  |> Symbol.Map.filter_map (fun symbol slot ->
      if
        Symbol.Module_id.equal (Symbol.module_id symbol) module_id
        && Symbol.owner symbol = In_file []
        && stays_abstract symbol slot
      then
        let real = settled types symbol in
        if stays_abstract symbol real then None else Some real
      else None)

(* Whether the interface [module_] declares a functor, or a module with one. *)
let declares_functor ~loaded module_ =
  Modules.pair_with ~loaded module_ module_
  |> List.exists (fun pair -> Modules.paired_functors ~loaded pair <> [])

(* What the interface says of the modules that this file defines, and [names] for
   everything else. *)
let as_declared (types : types) declared (names : Matching.names) :
    Matching.names =
  let is_declared symbol =
    Option.is_some (Defined_modules.symbol types.defined symbol)
  in
  let type_of symbol =
    if is_declared symbol then Symbol.Map.find symbol declared.types
    else names.type_of symbol
  in
  let value symbol =
    if is_declared symbol then Symbol.Map.find_opt symbol declared.values
    else names.value symbol
  in
  { type_of; value }

(* The definition of a functor as another one is as if its body applied that. *)
let in_body_of = Option.map Symbol.Application.functor_of_user

(* Each application in the files that are included, as this file knows its
   arguments. *)
let applications_in ({ realized; _ } : t) ~defined_as =
  Symbol.Instance_id.Map.bindings realized.applications
  |> List.map
       (fun
         (_, ({ application_id; applied_by; _ } as written : application))
         :
         Defined_functors.application
       ->
         {
           application_id =
             Defined_modules.application defined_as application_id;
           in_body_of = in_body_of applied_by;
           arguments = Of_another_file written;
         })

let application_here ~loaded ~defined_as
    { application = { application_id; _ } as application; applied_by; _ } :
    Defined_functors.application =
  {
    application_id = Defined_modules.application defined_as application_id;
    in_body_of = in_body_of applied_by;
    arguments = Defined_functors.here ~loaded application;
  }

(* A file is read in this order, as each step needs the ones before it:

     parts                     which declarations see which names
       |
     prepare_constants,        every `constexpr` constant waits, and every
     wait_for_types            function and variable, and the type with each
       |                       enumerator is known
     define_as_real,           every `type` waits, and so does each type of a
     add_definitions,          module that the interface only declares
     add_instance
       |
     check_real_types          the types of those modules, so that one that is
       |                       defined as itself is reported at the module
     define_waiting            every `type` has a type, but the members of the
       |                       structs are only read if a call in a type needs them
     Declaration_progress.read every function and variable has a type. A function
       |                       that a type needs has one already
     finish                    the members of the other structs that were written,
       |                       and of those of the interface
       |
     evaluate_constants        every `constexpr` constant has a value. One that
       |                       a type needs has one already
     add_instance_values       the functions and variables of instances
       |
     finish                    the members of the structs that these need
       |
     Passed_to_c.check         what C cannot pass in what is shared with it,
       |                       which can be in a member
     match_all                 each `module m : S = a;` is compared with `a`
       |
     applied                   each argument of a functor is compared with the
       |                       module type of its parameter
       |
     check_real_names          a type that is defined as itself through one
       |
     functions                 the bodies of the `constexpr` functions that no
                               constant has called

   What the interface has given is there from the start, as if it had been read
   by this. At the end only what belongs to the module is kept, and an abstract
   type that is still in a member is replaced by its definition.

   [included] can be what every module read so far declares, which can be thousands
   of modules. Only one that has seen the `.clmi` of this module can have something
   of it. So without an interface, [included] is taken as it is. *)
let read target ~loaded module_ origin ~interface ~included ~checks file =
  let declared = Option.value interface ~default:empty in
  let diagnostics = Diagnostics.create () in
  let values = ref Symbol.Map.empty in
  let decls = File.decls file in
  let defined = defined_modules ~loaded module_ decls in
  let defined_as =
    Defined_modules.create ~types:declared.types
      (List.concat_map
         (fun { result; implementation; _ } ->
           Modules.pair_with ~loaded result implementation)
         defined)
  in
  let included =
    match interface with
    | None -> included
    | Some _ -> with_real_applications defined_as included
  in
  let known = union declared included in
  let bodies =
    Elaborate.bodies ~structs:known.structs ~enums:known.enums
      ~nodiscard:known.nodiscard ~deprecated_members:known.deprecated_members
  in
  let rec types : types Lazy.t =
    lazy
      {
        module_;
        loaded;
        defined = defined_as;
        functors = None;
        diagnostics;
        given = known.types;
        progress = Symbol.Map.empty;
        mismatched = Given_names.empty;
        paths = [];
        values;
        known_values = known.values;
        constants = Constant_progress.create ();
        eval_const = (fun scope -> (Lazy.force checked_by).eval_const scope);
        constant_in_type = (fun scope -> (Lazy.force checked_by).constant scope);
        being_read = Symbol.Map.empty;
        enumerator_types = Symbol.Map.empty;
        declarations = Declaration_progress.create ();
        instance_values = Symbol.Map.empty;
        own_constants = lazy Symbol.Set.empty;
        bodies;
        real_values = None;
        reported_uses = Source.Span.Set.empty;
      }
  and checked_by : _ checks Lazy.t =
    lazy
      (checks
         {
           declarations =
             on_demand (Lazy.force types)
               ~has_interface:(Option.is_some interface);
           bodies;
         })
  in
  let types = Lazy.force types in
  let elaborate =
    Elaborate.create target (Modules.id module_) (Top_level origin) ~diagnostics
      ~bodies
      ~constant:(constant_in types module_)
      ~name:(named types module_) ~tag:(tagged types module_)
      ~declare:(enumerator types module_)
  in
  let parts =
    parts types module_ elaborate decls
    @ List.concat_map
        (defined_by_another ~loaded elaborate)
        (Modules.defined_by_others module_)
  in
  let scopes =
    List.filter_map
      (function
        | Scope scope -> Some scope
        | Instantiated _ | Matched _ | Defined_functor _ | Applied _ -> None)
      parts
  in
  types.own_constants <- lazy (constants_of scopes);
  let instantiated =
    List.filter_map
      (function
        | Instantiated instantiated -> Some instantiated
        | Scope _ | Matched _ | Defined_functor _ | Applied _ -> None)
      parts
  in
  let matched =
    List.filter_map
      (function
        | Matched matched -> Some matched
        | Scope _ | Instantiated _ | Defined_functor _ | Applied _ -> None)
      parts
  in
  let applications =
    List.filter_map
      (function
        | Applied application -> Some application
        | Scope _ | Instantiated _ | Matched _ | Defined_functor _ -> None)
      parts
  in
  let defined_functors =
    List.filter_map
      (function
        | Defined_functor defined -> Some defined
        | Scope _ | Instantiated _ | Matched _ | Applied _ -> None)
      parts
  in
  types.functors <-
    Some
      {
        made =
          Defined_functors.create ~loaded
            (List.filter_map
               (fun { functor_; is_sealed; _ } ->
                 if is_sealed then None else Some functor_)
               defined_functors)
            ~types:declared.types
            ~applications:
              (lazy
                (applications_in included ~defined_as
                @ List.map (application_here ~loaded ~defined_as) applications))
            ~real_argument:(Defined_modules.argument defined_as)
            ~real_application:(Defined_modules.application defined_as);
        made_in = elaborate;
      };
  let is_defined_later =
    match origin with
    | Interface -> is_defined_in_implementation ~loaded module_ decls
    | Implementation -> fun _ -> false
  in
  let inherited symbol ~used_at =
    let cyclic _ =
      Diagnostics.report diagnostics (defined_as_itself used_at);
      Ty.mutable_ Error
    in
    Symbol.Map.find_opt symbol declared.values
    |> Option.map (Value.substitute (real types ~cyclic))
  in
  let states =
    let params_at = ref Symbol.Map.empty
    and first_in_implementation = ref Symbol.Map.empty in
    List.map
      (fun { names; elaborate; decls } ->
        prepare_constants types names elaborate decls;
        let st =
          {
            module_ = names;
            diagnostics;
            elaborate;
            values;
            inherited;
            is_defined_later;
            shared = [];
            externs = [];
            params_at;
            first_in_implementation;
          }
        in
        let waiting = List.filter_map (wait_for_types types st) decls in
        ({ st; waiting } : scope_to_read))
      scopes
  in
  if Option.is_some interface then
    Elaborate.wait_for_given elaborate known.structs ~real:(real types);
  List.iter (define_as_real types) defined;
  List.iter (add_definitions types) scopes;
  List.iter (add_instance types) instantiated;
  (match (origin : Symbol.Body_id.origin) with
  | Implementation -> give_up_undefined types
  | Interface -> ());
  List.iter (check_real_types types) defined;
  define_waiting types;
  let of_modules =
    List.concat_map
      (fun ({ at; _ } as matched) ->
        types_in ~loaded matched |> List.map (fun (symbol, _) -> (symbol, at)))
      defined
  in
  let real = real types ~cyclic:not_cyclic in
  let included =
    match interface with
    | None -> included
    | Some _ -> substitute_all real included
  in
  let defined_for_c =
    let passed =
      Symbol.Map.bindings declared.values
      |> List.filter_map (fun (symbol, value) ->
          shared_with_c value |> Option.map (fun ty -> (symbol, ty)))
      |> Passed_to_c.abstract_types known.structs
    in
    defined_types types decls @ of_modules
    |> List.filter_map (fun (symbol, at) ->
        Symbol.Map.find_opt symbol passed
        |> Option.map (fun declaration : Passed_to_c.t ->
            {
              at;
              ty = (settled types symbol).ty;
              use = By_value;
              incomplete = Elaborate.incomplete elaborate;
              passed_by = Some (passed_in_interface declaration symbol);
            }))
  in
  values :=
    Symbol.Map.map (Value.substitute real) declared.values
    |> Symbol.Map.union first !values;
  List.iter
    (fun ({ waiting; st = _ } : scope_to_read) ->
      List.iter Declaration_progress.read waiting)
    states;
  Elaborate.finish elaborate;
  evaluate_constants types;
  Elaborate.finish elaborate;
  let definition = settled types in
  let known () : Matching.known =
    let found : Matching.names =
      { type_of = definition; value = value_of values ~included }
    in
    {
      loaded;
      wanted = as_declared types declared found;
      found;
      body = real.body;
      structs =
        (match interface with
        | None -> Elaborate.structs elaborate
        | Some _ ->
            Symbol.Body_id.Map.union first included.structs
              (Elaborate.structs elaborate));
      enums = Elaborate.enums elaborate;
    }
  in
  let given_bodies =
    let known = known () in
    function
    | Instantiated ({ instance = _; bindings } as instantiated) ->
        Instantiated
          { instance = match_given types known instantiated; bindings }
    | (Scope _ | Matched _ | Defined_functor _ | Applied _) as part -> part
  in
  let add_values = function
    | Instantiated { instance; _ } ->
        add_instance_values types values ~included instance;
        check_sizes types values ~included instance
    | Scope _ | Matched _ | Defined_functor _ | Applied _ -> ()
  in
  List.map given_bodies parts |> List.iter add_values;
  Elaborate.finish elaborate;
  defined_for_c @ List.concat_map (fun { st; _ } -> st.shared) states
  |> in_file_order
  |> Passed_to_c.check
       (Elaborate.structs elaborate)
       ~module_id:(Modules.id module_)
  |> Diagnostics.report_all diagnostics;
  let incomplete = Elaborate.incomplete elaborate
  and is_assignable =
    let { Matching.structs; _ } = known () in
    Value_facts.is_assignable (fun id -> Symbol.Body_id.Map.find_opt id structs)
  in
  let names, known =
    let known = known () in
    let names, inside = match_all types known (defined @ matched) in
    defined_functors
    |> List.fold ~init:(names, inside) (fun (names, inside) functor_ ->
        let found, inside =
          check_functor types inside ~is_assignable ~incomplete functor_
        in
        (union_names found names, inside))
  in
  let applied, functors =
    ( List.map (applied types known ~is_assignable ~incomplete) applications,
      List.concat_map
        (fun { functor_ = { given_functors; _ }; _ } -> given_functors)
        defined_functors
      |> functors_given types
           (Matching.known_with names known.known)
           ~in_parameters:known.known ~is_assignable ~incomplete ~elaborate )
  in
  let argument_of =
    match origin with
    | Interface ->
        declared_modules ~loaded module_ decls
        |> List.filter_map Modules.instance_id
        |> List.map (fun instance -> (instance, None))
        |> List.to_seq |> Symbol.Instance_id.Map.of_seq
    | Implementation ->
        List.map
          (fun { functor_ = { definition; _ }; _ } ->
            Modules.arguments_of_parameters ~loaded definition.arguments)
          defined_functors
        |> List.fold
             ~init:(Defined_modules.arguments defined_as)
             (Symbol.Instance_id.Map.union first)
        |> Symbol.Instance_id.Map.map Option.some
  in
  let realized =
    let applications =
      List.map (fun ({ instance_id; _ } as made) -> (instance_id, made)) applied
      |> List.to_seq |> Symbol.Instance_id.Map.of_seq
    in
    let declare_functors =
      if declares_functor ~loaded module_ then
        Symbol.Module_id.Set.singleton (Modules.id module_)
      else Symbol.Module_id.Set.empty
    in
    let names =
      match origin with
      | Interface -> names
      | Implementation ->
          let abstract_types =
            completed_types types (Modules.id module_) declared
          in
          {
            names with
            type_of = Symbol.Map.union first abstract_types names.type_of;
          }
    in
    union_realized
      { names; argument_of; functors; applications; declare_functors }
      (substitute_realized real declared.realized)
  in
  check_real_names types realized.names matched;
  let real_values =
    Real_values.create (union_realized realized included.realized)
  in
  types.real_values <- Some real_values;
  List.iter
    (fun { application; _ } ->
      check_static_arguments types known.known real_values application)
    applications;
  check_static_definitions types known.known real_values decls ~defined
    ~defined_functors;
  let functions, function_diagnostics = (Lazy.force checked_by).functions () in
  Diagnostics.report_all diagnostics function_diagnostics;
  let applied_here =
    List.concat_map
      (fun { application; _ } -> made_with application)
      applications
    @ List.concat_map
        (fun { functor_ = { given_functors; _ }; _ } ->
          made_with_given given_functors)
        defined_functors
    |> List.concat_map (fun ({ pairs; _ } : Modules.application) ->
        List.filter_map
          (fun ({ other; _ } : Modules.paired) ->
            Modules.made_by_application other)
          (Modules.pairs_at ~loaded pairs))
    |> Symbol.Application.Set.of_list
  in
  let is_own module_id application =
    Symbol.Module_id.equal (Modules.id module_) module_id
    ||
    match application with
    | Some id -> Symbol.Application.Set.mem id applied_here
    | None -> false
  in
  let is_own_body id =
    is_own (Symbol.Body_id.module_id id) (Symbol.Body_id.application id)
  in
  let own_types types =
    types
    |> Symbol.Map.filter (fun symbol _ ->
        is_own (Symbol.module_id symbol) (Symbol.application symbol))
    |> Symbol.Map.mapi (fun symbol _ -> definition symbol)
  in
  let defined_types =
    Symbol.Map.union first (own_types types.progress) (own_types types.given)
  in
  let structs =
    Elaborate.structs elaborate
    |> Symbol.Body_id.Map.filter (fun id _ -> is_own_body id)
    |> Symbol.Body_id.Map.map (Ty.substitute_body real)
  in
  let enums =
    Elaborate.enums elaborate
    |> Symbol.Body_id.Map.filter (fun id _ -> is_own_body id)
  in
  let deprecated_members =
    Elaborate.deprecated_members bodies |> Deprecated_members.filter is_own_body
  and nodiscard =
    Elaborate.nodiscard bodies
    |> Nodiscard_types.filter ~is_own_body ~is_own:(fun symbol ->
        is_own (Symbol.module_id symbol) (Symbol.application symbol))
  in
  let own =
    {
      values = !values;
      types = defined_types;
      structs;
      enums;
      nodiscard;
      deprecated_members;
      realized;
    }
  in
  let externs =
    List.concat_map (fun { st; _ } -> st.externs) states
    |> List.sort (fun (_, (a : Source.Span.t)) (_, (b : Source.Span.t)) ->
        Source.Offset.compare a.start b.start)
  in
  let at_top =
    List.filter
      (fun ({ applied_by; _ } : application) -> Option.is_none applied_by)
      applied
  in
  ( ( {
        own;
        included;
        applications = at_top;
        real = Option.map (Fun.const real) interface;
        externs;
        noted =
          (let member_declarations = Elaborate.member_declarations elaborate
           and paths = types.paths in
           lazy
             (List.fold_left
                (fun names path -> Named.add_path path names)
                member_declarations paths));
      },
      functions ),
    Diagnostics.to_list diagnostics )
