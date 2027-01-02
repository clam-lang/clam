module Parts = Map.Make (Int)
module Body_id = Symbol.Body_id

type fill = Zero | Unset
type block = int

type value =
  | Integer of Integer.typed_value
  | Floating of { ty : Floating.t; value : Floating.value }
  | Bool of bool
  | Null
  | Function of Core.global
  | Pointer of pointer
  | Alignment of Core.ty
  | Parts of { set : value Parts.t; rest : fill }
  | Union of { member : int; value : value }
  | Case of { case : int; payload : value }
  | Filled of fill

and pointer = { target : target; path : step list; pointee : Core.ty }

and target =
  | Local of block
  | Text of { element : Integer.t; units : int iarray }
  | Nowhere

and step =
  | Field of int
  | Alternative of int
  | Payload of int
  | Element of { index : int; length : int }

type function_ = { fn : Core.fn; declared_const : Core.local list }

type bodies = {
  body_of : Body_id.t -> Core.body;
  mutable converted : Core.body Body_id.Map.t;
  mutable empty : bool Body_id.Map.t;
      (** whether each struct, union and enum union takes no room *)
  mutable first_sized : int option Body_id.Map.t;
      (** the first member of each struct that takes room *)
}

let bodies body_of =
  {
    body_of;
    converted = Body_id.Map.empty;
    empty = Body_id.Map.empty;
    first_sized = Body_id.Map.empty;
  }

let body_of bodies id =
  match Body_id.Map.find_opt id bodies.converted with
  | Some body -> body
  | None ->
      let body = bodies.body_of id in
      bodies.converted <- Body_id.Map.add id body bodies.converted;
      body

type problem =
  | Undefined of Arithmetic.undefined
  | Freed
  | Reinterpreted
  | Called_as_another_type
  | Inactive_member
  | Volatile
  | Writes_text
  | Writes_const
  | Not_constant
  | Compares_functions

type place = { function_ : Symbol.t; at : Source.Span.t }

type 'stop failure =
  | Failed of { problem : problem; places : place list }
  | Too_many_steps
  | Too_deep
  | Stack_full of { nested : int }
  | Stopped of 'stop

(* A read of a part that was never set. [Check] reports a variable that may be
   read before it is set, and a function with an error does not run, so this is
   a mistake of the compiler. *)
let never_set () = failwith "a read of a part that was never set"

(* An evaluation stops by raising one of these, and [call] catches them. A
   [Stop] gets the span of the statement that it is raised in when it leaves
   that statement, which makes it a [Failed_at]. When that leaves the function,
   it is a [Callee_failed] with the function in its [places], and the statement
   with the call makes it a [Failed_at] again:

     int ratio(int n) { return divide(n, 0); }     [ ratio; divide ]
     int divide(int a, int b) { return a / b; }    [ divide ] *)
exception Stop of problem

exception
  Failed_at of {
    problem : problem;
    at : Source.Span.t;
    inside : place list;  (** the [places] of the function that it calls *)
  }

exception Callee_failed of { problem : problem; places : place list }
exception Out_of_steps
exception Out_of_depth
exception Callee_stopped

let stop problem = raise (Stop problem)
let undefined undefined = stop (Undefined undefined)

type cell = {
  mutable value : value;
  declared : Core.slot;
      (** of the local, `const` if the program declares it so, as in `const int
          i = 7;` *)
}
(** What a block holds, and what it was declared as. *)

type 'stop run = {
  memory : (block, cell) Hashtbl.t;
  mutable next_block : block;
  mutable steps_left : int;
  mutable depth_left : int;  (** how many more calls can be nested *)
  find : Core.global -> (function_, 'stop) result;
  mutable stopped : 'stop option;  (** what [find] gave, once it has failed *)
  bodies : bodies;
  floating : Arithmetic.floating_rule;
}

module Indexes = Set.Make (Int)

type frame = {
  locals : (int, block) Hashtbl.t;  (** by the index of the local *)
  declared_const : Indexes.t;  (** the indexes of the locals *)
}

(* What a place leads to: a part of what a pointer can point into, or the tag of
   an enum union, which can only be read. *)
type location =
  | Part of { target : target; path : step list; slot : Core.slot }
  | Tag_of of { target : target; path : step list; ty : Integer.t }

(* Whether a place is read or written, or only its address is taken. Then its
   last index can be the length, as in `&xs[4]` for the end of `xs[4..]`. *)
type use = Access | Address
type control = Next | Breaking of Core.label | Returning of value

let count_step run =
  run.steps_left <- run.steps_left - 1;
  if run.steps_left < 0 then raise Out_of_steps

(* A block for [local] of [frame], which holds [value]. *)
let new_block run frame (local : Core.local) value =
  let block = run.next_block in
  run.next_block <- block + 1;
  let declared : Core.slot =
    if Indexes.mem local.index frame.declared_const then
      { local.slot with access = { local.slot.access with constness = Const } }
    else local.slot
  in
  Hashtbl.replace run.memory block { value; declared };
  Hashtbl.replace frame.locals local.index block;
  block

(* A block that is freed is removed, so that the memory of an evaluation is as
   large as what is live in it. A pointer still has the number of the block,
   which no other block gets. *)
let free run block = Hashtbl.remove run.memory block

let live_cell run block =
  match Hashtbl.find_opt run.memory block with
  | Some cell -> cell
  | None -> stop Freed

(* {1 Numbers} *)

(* Every integer that the evaluation itself makes is made here. One that its type
   does not have, as 255 of a signed `char`, would only show as a wrong result. *)
let integer ty value =
  if Integer.fits ty value then Integer { Integer.ty; value }
  else failwith "an integer that its type does not have"

let int_of = function
  | Integer { value; _ } -> value
  | Bool b -> Z.of_int (Bool.to_int b)
  | Alignment _ -> stop Not_constant
  | Floating _ | Null | Function _ | Pointer _ | Parts _ | Union _ | Case _
  | Filled _ ->
      failwith "an integer of another value"

let floating_of = function
  | Floating { value; _ } -> value
  | Integer _ | Bool _ | Null | Function _ | Pointer _ | Alignment _ | Parts _
  | Union _ | Case _ | Filled _ ->
      failwith "a floating number of another value"

let truth = function
  | Bool b -> b
  | Integer _ | Floating _ | Null | Function _ | Pointer _ | Alignment _
  | Parts _ | Union _ | Case _ | Filled _ ->
      failwith "a condition that is not a `bool`"

let checked = function Ok value -> value | Error problem -> undefined problem

(* {1 Reading and writing parts of values} *)

(* The part [i] of a struct, a slice or an array. *)
let part i ~set ~rest =
  Parts.find_opt i set |> Option.value ~default:(Filled rest)

let in_bounds index ~length = if index >= length then undefined Out_of_bounds

let rec value_in value path =
  match (path, value) with
  | [], _ -> value
  | (Field i | Element { index = i; _ }) :: _, _ when i < 0 ->
      undefined Out_of_bounds
  | Element { index; length } :: _, _ when index >= length ->
      undefined Out_of_bounds
  | (Field i | Element { index = i; _ }) :: path, Parts { set; rest } ->
      value_in (part i ~set ~rest) path
  | (Field _ | Element _ | Alternative _) :: path, Filled fill ->
      value_in (Filled fill) path
  | Alternative i :: path, Union { member; value } ->
      if member = i then value_in value path else stop Inactive_member
  | Payload i :: path, Case { case; payload } ->
      if case = i then value_in payload path else stop Inactive_member
  | Payload 0 :: path, Filled Zero -> value_in (Filled Zero) path
  | Payload _ :: _, Filled Zero -> stop Inactive_member
  | Payload _ :: _, Filled Unset -> never_set ()
  | ( (Field _ | Element _) :: _,
      ( Integer _ | Floating _ | Bool _ | Null | Function _ | Pointer _
      | Alignment _ | Union _ | Case _ ) )
  | ( Alternative _ :: _,
      ( Integer _ | Floating _ | Bool _ | Null | Function _ | Pointer _
      | Alignment _ | Parts _ | Case _ ) )
  | ( Payload _ :: _,
      ( Integer _ | Floating _ | Bool _ | Null | Function _ | Pointer _
      | Alignment _ | Parts _ | Union _ ) ) ->
      failwith "a path into a value of another kind"

(* [value] with [new_value] at the end of [path]. A whole member of a union can
   be set whatever member it held, but not a part of one that it does not hold:

     u.f = 1.5;      fine: u holds f from now on
     u.p.x = 1;      an error if u held f *)
let rec with_value value path new_value =
  let parts i path ~set ~rest =
    let changed = with_value (part i ~set ~rest) path new_value in
    Parts { set = Parts.add i changed set; rest }
  in
  match (path, value) with
  | [], _ -> new_value
  | Element { index; length } :: _, _ when index >= length || index < 0 ->
      undefined Out_of_bounds
  | (Field i | Element { index = i; _ }) :: path, Parts { set; rest } ->
      parts i path ~set ~rest
  | (Field i | Element { index = i; _ }) :: path, Filled rest ->
      parts i path ~set:Parts.empty ~rest
  | Alternative i :: path, Union { member; value } when member = i ->
      Union { member; value = with_value value path new_value }
  | Alternative i :: [], Union _ -> Union { member = i; value = new_value }
  | Alternative _ :: _, Union _ -> stop Inactive_member
  | Alternative i :: path, Filled fill ->
      Union { member = i; value = with_value (Filled fill) path new_value }
  | Payload i :: path, Case { case; payload } when case = i ->
      Case { case; payload = with_value payload path new_value }
  | Payload _ :: _, Case _ -> stop Inactive_member
  | Payload 0 :: path, Filled Zero ->
      Case { case = 0; payload = with_value (Filled Zero) path new_value }
  | Payload _ :: _, Filled Zero -> stop Inactive_member
  | Payload _ :: _, Filled Unset -> never_set ()
  | ( (Field _ | Element _) :: _,
      ( Integer _ | Floating _ | Bool _ | Null | Function _ | Pointer _
      | Alignment _ | Union _ | Case _ ) )
  | ( Alternative _ :: _,
      ( Integer _ | Floating _ | Bool _ | Null | Function _ | Pointer _
      | Alignment _ | Parts _ | Case _ ) )
  | ( Payload _ :: _,
      ( Integer _ | Floating _ | Bool _ | Null | Function _ | Pointer _
      | Alignment _ | Parts _ | Union _ ) ) ->
      failwith "a path into a value of another kind"

let value_at run target path =
  match (target, path) with
  | Local block, _ -> value_in (live_cell run block).value path
  | Text { element; units }, [ Element { index; length } ] ->
      in_bounds index ~length;
      let unit =
        if index < Iarray.length units then Iarray.get units index else 0
      in
      integer element (Integer.wrap element (Z.of_int unit))
  | Text _, _ -> failwith "a path into a string literal that is not an index"
  | Nowhere, _ -> undefined Out_of_bounds

(* A value as it is read from a place of type [ty]: the zero of a number, and an
   error for one that was never set. An aggregate is read as it is. *)
let read (ty : Core.ty) value =
  match (value, ty) with
  | ( Filled Unset,
      (Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _) ) ->
      never_set ()
  | Filled Zero, Integer ty -> integer ty Z.zero
  | Filled Zero, Floating ty -> Floating { ty; value = Floating.zero }
  | Filled Zero, Bool -> Bool false
  | Filled Zero, (Pointer _ | Function_pointer _) -> Null
  | ( _,
      ( Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ | Void
      | Adt _ | Abstract _ | Array _ | Slice _ ) ) ->
      value

(* {1 Places} *)

(* The step to a member of what has the type [outer]. *)
let member_step bodies (outer : Core.ty) index =
  match outer with
  | Adt id -> (
      match body_of bodies id with
      | Struct _ -> Field index
      | Union _ -> Alternative index
      | Enum_union _ -> Payload index)
  | Slice _ -> Field index
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Abstract _ | Array _ ->
      failwith "a member of another type"

let pointer_of = function
  | Pointer pointer -> pointer
  | Null -> undefined Null_pointer
  | Integer _ | Floating _ | Bool _ | Function _ | Alignment _ | Parts _
  | Union _ | Case _ | Filled _ ->
      failwith "a pointer of another value"

(* The last index of [path], moved by [by] elements, as `p[2]` moves from where
   `p` points. A pointer to one object can only be moved by 0. *)
let moved path by ~use =
  let limit length =
    match use with Access -> length - 1 | Address -> length
  in
  match List.rev path with
  | Element { index; length } :: outer ->
      let index = index + by in
      if index < 0 || index > limit length then undefined Out_of_bounds;
      List.rev (Element { index; length } :: outer)
  | ([] | (Field _ | Alternative _ | Payload _) :: _) when by = 0 -> path
  | [] | (Field _ | Alternative _ | Payload _) :: _ -> undefined Out_of_bounds

let rec operand run frame : Core.operand -> value = function
  | Constant constant -> of_constant constant
  | Load place -> load run frame place

and of_constant : Core.constant -> value = function
  | Integer_value { ty; value } -> Integer { ty; value }
  | Floating_value { ty; value } -> Floating { ty; value }
  | Bool_value b -> Bool b
  | Null _ -> Null
  | Function { global; _ } -> Function global
  | Text { element; units } ->
      let length = Iarray.length units + 1 in
      Pointer
        {
          target = Text { element; units };
          path = [ Element { index = 0; length } ];
          pointee = Integer element;
        }
  | Zero _ -> Filled Zero
  | Align_of { ty; _ } -> Alignment ty

(* An index that does not fit an OCaml [int] is out of bounds of any array. *)
and index_of run frame (index : Core.index) =
  let value =
    match index with
    | Index_constant { value; _ } -> value
    | Index_local local ->
        int_of (load run frame { root = Local local; projections = [] })
  in
  if Z.fits_int value then Z.to_int value else undefined Out_of_bounds

and locate run frame ~use ({ root; projections } : Core.place) =
  let start =
    match root with
    | Local local ->
        Part
          {
            target = Local (Hashtbl.find frame.locals local.index);
            path = [];
            slot = local.slot;
          }
    | Global _ -> failwith "a variable of a module in a `constexpr` function"
  in
  let rec go location = function
    | [] -> location
    | projection :: rest ->
        let use = match rest with [] -> use | _ :: _ -> Access in
        go (project run frame location projection ~use) rest
  in
  go start projections

and project run frame location (projection : Core.projection) ~use =
  match location with
  | Tag_of _ -> failwith "a part of a tag"
  | Part { target; path; slot } -> (
      let next = Core_type.of_projection slot projection in
      let at path = Part { target; path; slot = next } in
      match projection with
      | Deref ->
          let { target; path; _ } = pointer_of (location_value run location) in
          Part { target; path; slot = next }
      | Member { member; _ } ->
          at (path @ [ member_step run.bodies slot.ty member.index ])
      | Tag ty -> Tag_of { target; path; ty }
      | Element index ->
          let length =
            match slot.ty with
            | Array { length; _ } -> length
            | Integer _ | Floating _ | Bool | Void | Pointer _
            | Function_pointer _ | Adt _ | Abstract _ | Slice _ ->
                failwith "an element of what is not an array"
          in
          let index = index_of run frame index in
          let limit =
            match use with Access -> length - 1 | Address -> length
          in
          if index < 0 || index > limit then undefined Out_of_bounds;
          at (path @ [ Element { index; length } ])
      | Deref_element index ->
          let pointer = pointer_of (location_value run location) in
          let path = moved pointer.path (index_of run frame index) ~use in
          Part { target = pointer.target; path; slot = next })

and location_value run = function
  | Part { target; path; slot } -> read slot.ty (value_at run target path)
  | Tag_of { target; path; ty } -> (
      match value_at run target path with
      | Case { case; _ } -> integer ty (Z.of_int case)
      | Filled Zero -> integer ty Z.zero
      | Filled Unset -> never_set ()
      | Integer _ | Floating _ | Bool _ | Null | Function _ | Pointer _
      | Alignment _ | Parts _ | Union _ ->
          failwith "the tag of what is not an enum union")

and load run frame place =
  location_value run (locate run frame ~use:Access place)

(* The slot of the member at index [i] of a struct or a union. It raises on a
   padding, which has none. *)
let member_slot (decls : Core.member_decl iarray) i : Core.slot =
  match Iarray.get decls i with
  | Whole slot | Bits { slot; _ } -> slot
  | Padding _ -> failwith "a path into padding"

(* The slot of the part at [step] of what is in [outer]. A member of a struct
   or a union has the access of its declaration, and an element that of its
   array. *)
let step_slot bodies (outer : Core.slot) step : Core.slot =
  let member id i : Core.slot =
    match body_of bodies id with
    | Struct decls | Union decls -> member_slot decls i
    | Enum_union { payloads; _ } -> Iarray.get payloads i
  in
  match (outer.ty, step) with
  | Adt id, (Field i | Alternative i | Payload i) -> member id i
  | (Slice _ as slice), Field i ->
      member_slot (Core_type.slice_members (Core_type.slice_element slice)) i
  | Array { element; _ }, Element _ -> { outer with ty = element }
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
      | Abstract _ | Array _ | Slice _ | Adt _ ),
      (Field _ | Alternative _ | Payload _ | Element _) ) ->
      failwith "a path into a value of another type"

(* Whether the part at [path] of [cell] is `const`, or is in what is. *)
let is_const bodies (cell : cell) path =
  let rec go (slot : Core.slot) path =
    match (slot.access.constness, path) with
    | Const, _ -> true
    | Mutable, [] -> false
    | Mutable, step :: path -> go (step_slot bodies slot step) path
  in
  go cell.declared path

(* A write through a pointer can reach what is `const`, after a cast, which is
   undefined in C:

     const int i = 7;
     int* p = (int* )(&i);
     *p = 8;                 stops with [Writes_const]

   A write without a pointer to what is declared `const` is its first value, as
   `i = 7` in Core: [Check] allows no other. *)
let write run frame (place : Core.place) value =
  let through_pointer =
    List.exists Core_type.is_through_pointer place.projections
  in
  match locate run frame ~use:Access place with
  | Part { target = Local block; path; _ } ->
      let cell = live_cell run block in
      if through_pointer && is_const run.bodies cell path then stop Writes_const;
      cell.value <- with_value cell.value path value
  | Part { target = Text _; _ } -> stop Writes_text
  | Part { target = Nowhere; _ } -> undefined Out_of_bounds
  | Tag_of _ -> failwith "a write to a tag"

let address run frame place =
  match locate run frame ~use:Address place with
  | Part { target; path; slot } -> Pointer { target; path; pointee = slot.ty }
  | Tag_of _ -> failwith "the address of a tag"

(* {1 Steps} *)

(* {2 Comparing pointers} *)

(* How two pointers compare: as numbers if they point into one array, as equal
   if they have one address, or only as not equal if they point to different
   objects. *)
type order = Ordered of int | Unequal

(* Where a part of an object starts: where the object does, or after that. *)
type offset = At_start | After_start

(* Whether a value of [ty] takes no room, as `Void` and `int[0]` do. Then its
   address can be that of what follows it. *)
let rec is_empty bodies (ty : Core.ty) =
  match ty with
  | Void -> true
  | Array { element; length } -> length = 0 || is_empty bodies element
  | Adt id -> (
      match Body_id.Map.find_opt id bodies.empty with
      | Some empty -> empty
      | None ->
          let empty =
            match body_of bodies id with
            | Core.Struct decls | Union decls ->
                Iarray.for_all (is_empty_member bodies) decls
            | Enum_union _ -> false
          in
          bodies.empty <- Body_id.Map.add id empty bodies.empty;
          empty)
  | Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ | Slice _ ->
      false
  | Abstract _ -> failwith "a value of an abstract type"

and is_empty_member bodies : Core.member_decl -> bool = function
  | Whole slot -> is_empty bodies slot.ty
  | Bits { width; _ } | Padding { width; _ } -> width = 0

(* Where the member [index] of the struct [id] starts: after the start if a
   member before it takes room. *)
let member_offset bodies id index =
  let first_sized =
    match Body_id.Map.find_opt id bodies.first_sized with
    | Some first -> first
    | None ->
        let first =
          match body_of bodies id with
          | Core.Struct decls ->
              Iarray.find_index
                (fun decl -> not (is_empty_member bodies decl))
                decls
          | Union _ | Enum_union _ ->
              failwith "a member of what is not a struct"
        in
        bodies.first_sized <- Body_id.Map.add id first bodies.first_sized;
        first
  in
  match first_sized with
  | Some first when first < index -> After_start
  | Some _ | None -> At_start

(* Where the part at [step] of what is in [outer] starts. A member of a union
   starts where the union does, and a payload after the tag of its enum
   union. *)
let step_offset bodies (outer : Core.slot) step =
  match (outer.ty, step) with
  | Adt id, Field index -> member_offset bodies id index
  | Slice _, Field 0 -> At_start
  | Slice _, Field _ -> After_start
  | Adt _, Alternative _ -> At_start
  | Adt _, Payload _ -> After_start
  | Array { element; _ }, Element { index; _ } ->
      if index = 0 || is_empty bodies element then At_start else After_start
  | ( ( Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
      | Abstract _ | Array _ | Slice _ | Adt _ ),
      (Field _ | Alternative _ | Payload _ | Element _) ) ->
      failwith "a path into a value of another type"

(* Where the end of [path] starts in what has the slot [slot], and the slot
   there. It is after the start if one step is: no step goes back. *)
let path_offset bodies slot path =
  List.fold_left
    (fun (offset, slot) step ->
      let offset =
        match (offset, step_offset bodies slot step) with
        | At_start, At_start -> At_start
        | After_start, _ | _, After_start -> After_start
      in
      (offset, step_slot bodies slot step))
    (At_start, slot) path

(* Whether the address at [path] of [cell] can be that of another object, or of
   another part of [cell]: one past the end of an array, as `&xs[4]` of an
   `int[4]`, or an empty part. *)
let can_touch_another run (cell : cell) path =
  let past_the_end =
    match List.rev path with
    | Element { index; length } :: _ -> index = length
    | [] | (Field _ | Alternative _ | Payload _) :: _ -> false
  in
  let _, slot = path_offset run.bodies cell.declared path in
  past_the_end || is_empty run.bodies slot.ty

(* How the addresses at the paths [p] and [q] of [cell] compare. Each part of a
   struct has its own address, but a struct and its first member share one, as
   do an array and its first element, and the members of a union:

     &s == &s.x           equal
     &u.i == &u.f         equal
     &s.x == &s.y         not equal
     &s.a[2] == &s.b      not known: one past the end of `a`
                          may be where `b` starts *)
let order_in_block run (cell : cell) ~whole_p ~whole_q =
  let offset slot path = fst (path_offset run.bodies slot path) in
  let touches () =
    can_touch_another run cell whole_p || can_touch_another run cell whole_q
  in
  let rec go (slot : Core.slot) p q =
    match (p, q) with
    | [], [] -> Ordered 0
    | [], rest | rest, [] -> (
        match offset slot rest with
        | At_start -> Ordered 0
        | After_start -> Unequal)
    | a :: p, b :: q when a = b -> go (step_slot run.bodies slot a) p q
    | Element { index = i; _ } :: p, Element { index = j; _ } :: q -> (
        match (slot.ty, p, q) with
        | Array { element; _ }, _, _ when is_empty run.bodies element ->
            stop Not_constant
        | _, [], [] -> Ordered (Int.compare i j)
        | _, _, _ ->
            if touches () then stop Not_constant else Ordered (Int.compare i j))
    | Field _ :: _, Field _ :: _ ->
        if touches () then stop Not_constant else Unequal
    | (Alternative _ as a) :: p, (Alternative _ as b) :: q
    | (Payload _ as a) :: p, (Payload _ as b) :: q -> (
        let at_a = offset (step_slot run.bodies slot a) p in
        let at_b = offset (step_slot run.bodies slot b) q in
        match (at_a, at_b) with
        | At_start, At_start -> Ordered 0
        | At_start, After_start | After_start, At_start -> Unequal
        | After_start, After_start -> stop Not_constant)
    | (Field _ | Element _ | Alternative _ | Payload _) :: _, _ :: _ ->
        failwith "two paths into a value of two kinds"
  in
  go cell.declared whole_p whole_q

(* Two pointers to functions stop the evaluation, also to one function: two
   names can be one function, which only [Mono] finds out.

     module viewed : Getter = counter;    viewed::get is counter::get

   Two pointers to different blocks are not equal, unless one can point past
   its object, where the other object can start. C++ leaves that comparison
   unspecified, so it is no constant expression ([expr.eq]). *)
let pointer_order run a b =
  match (a, b) with
  | Null, Null -> Ordered 0
  | Function _, Function _ -> stop Compares_functions
  | ( Pointer { target = Local x; path = p; _ },
      Pointer { target = Local y; path = q; _ } ) ->
      let cell_x = live_cell run x in
      let cell_y = live_cell run y in
      if x = y then order_in_block run cell_x ~whole_p:p ~whole_q:q
      else if can_touch_another run cell_x p || can_touch_another run cell_y q
      then stop Not_constant
      else Unequal
  | Pointer { target = Text _ | Nowhere; _ }, _
  | _, Pointer { target = Text _ | Nowhere; _ } ->
      stop Not_constant
  | (Null | Function _ | Pointer _), (Null | Function _ | Pointer _) -> Unequal
  | ( ( Integer _ | Floating _ | Bool _ | Alignment _ | Parts _ | Union _
      | Case _ | Filled _ ),
      _ )
  | ( (Null | Function _ | Pointer _),
      ( Integer _ | Floating _ | Bool _ | Alignment _ | Parts _ | Union _
      | Case _ | Filled _ ) ) ->
      failwith "a comparison of a pointer with another value"

let compare run (op : Operator.compare) a b =
  match (a, b) with
  | Alignment _, _ | _, Alignment _ -> stop Not_constant
  | (Integer _ | Bool _), (Integer _ | Bool _) ->
      Operator.holds op (Z.compare (int_of a) (int_of b))
  | Floating { value = x; _ }, Floating { value = y; _ } ->
      Floating.compare op x y
  | (Null | Function _ | Pointer _), (Null | Function _ | Pointer _) -> (
      match (pointer_order run a b, op) with
      | Ordered order, _ -> Operator.holds op order
      | Unequal, Eq -> false
      | Unequal, Ne -> true
      | Unequal, (Lt | Gt | Le | Ge) -> stop Not_constant)
  | ( ( Integer _ | Floating _ | Bool _ | Null | Function _ | Pointer _
      | Parts _ | Union _ | Case _ | Filled _ ),
      _ ) ->
      failwith "a comparison of values of two kinds"

(* A cast of [value] to the type [into]. A pointer can be seen as
   one to the type of what it points to, or to `void`, and nothing else. *)
let cast (into : Core.ty) value =
  match (into, value) with
  | Integer ty, (Integer _ | Bool _) ->
      integer ty (Integer.wrap ty (int_of value))
  | Floating ty, Floating { value; _ } ->
      Floating { ty; value = Floating.round ty value }
  | Floating ty, (Integer _ | Bool _) ->
      Floating { ty; value = Floating.of_integer ty (int_of value) }
  | Pointer { pointee; _ }, Alignment _ ->
      Pointer { target = Nowhere; path = []; pointee }
  | (Integer _ | Function_pointer _), Alignment _ -> stop Not_constant
  | (Pointer _ | Function_pointer _), Null -> Null
  | Pointer { pointee = Void; _ }, Pointer _ -> value
  | Pointer { pointee; _ }, Pointer pointer
    when Core_type.equal pointer.pointee pointee ->
      value
  | Function_pointer _, Function _ -> value
  | (Integer _ | Pointer _ | Function_pointer _), _ -> stop Reinterpreted
  | (Floating _ | Bool | Void | Adt _ | Abstract _ | Array _ | Slice _), _ ->
      failwith "a cast that Core does not have"

let check_bound (kind : Core.bound_kind) value limit =
  let fits =
    Z.sign value >= 0
    &&
    match kind with
    | Index -> Z.lt value limit
    | Slice_end | Slice_start -> Z.leq value limit
  in
  if fits then integer Integer.size value else undefined Out_of_bounds

(* The indexes of the members of a struct that are not padding, which is what a
   [Make_struct] has a value for. *)
let struct_members bodies (ty : Core.ty) =
  match ty with
  | Slice _ -> [ 0; 1 ]
  | Adt id -> (
      match body_of bodies id with
      | Struct decls ->
          Iarray.to_list decls
          |> List.mapi (fun i (decl : Core.member_decl) ->
              match decl with Whole _ | Bits _ -> Some i | Padding _ -> None)
          |> List.filter_map Fun.id
      | Union _ | Enum_union _ -> failwith "a struct of a union")
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Abstract _ | Array _ ->
      failwith "a struct of another type"

let parts values =
  let set =
    Iarray.to_seq values |> Seq.mapi (fun i value -> (i, value)) |> Parts.of_seq
  in
  Parts { set; rest = Zero }

let aggregate bodies (values : value Core.aggregate) =
  match values with
  | Make_struct (ty, values) ->
      let set =
        List.combine (struct_members bodies ty) values |> Parts.of_list
      in
      Parts { set; rest = Zero }
  | Make_union { member; value; _ } -> Union { member = member.index; value }
  | Make_case { case; payload; _ } -> Case { case = case.index; payload }
  | Make_array { values; _ } -> parts values

let map_aggregate f : Core.operand Core.aggregate -> value Core.aggregate =
  function
  | Make_struct (ty, values) -> Make_struct (ty, List.map f values)
  | Make_union union -> Make_union { union with value = f union.value }
  | Make_case case -> Make_case { case with payload = f case.payload }
  | Make_array array ->
      Make_array { array with values = Iarray.map f array.values }

let rvalue run frame (rvalue : Core.rvalue) =
  let operand = operand run frame in
  let int_operand o = int_of (operand o) in
  match rvalue with
  | Use o -> operand o
  | Address_of { place; slot = _ } -> address run frame place
  | Aggregate values -> aggregate run.bodies (map_aggregate operand values)
  | Check_bound { kind; value; limit; _ } ->
      check_bound kind (int_operand value) (int_operand limit)
  | Cast (ty, o) -> cast ty (operand o)
  | In_range { ty; value; range; _ } ->
      let value = int_operand value in
      if Integer.is_in range value then integer ty value
      else undefined (Outside range)
  | Floating_to_integer { into; value; _ } ->
      let value =
        checked (Arithmetic.truncate into (floating_of (operand value)))
      in
      integer into value
  | Assert_present { pointer; _ } -> (
      match operand pointer with
      | Null -> undefined Null_pointer
      | value -> value)
  | Arith { op; ty; lhs; rhs; _ } ->
      let a = int_operand lhs in
      let b = int_operand rhs in
      integer ty (checked (Arithmetic.integer ty op a b))
  | Bit_not (ty, o) -> integer ty (Integer.wrap ty (Z.lognot (int_operand o)))
  | Floating_arith { op; ty; lhs; rhs } ->
      let a = floating_of (operand lhs) in
      let b = floating_of (operand rhs) in
      Floating
        { ty; value = checked (Arithmetic.floating run.floating ty op a b) }
  | Floating_negate (ty, o) ->
      Floating { ty; value = Floating.negate (floating_of (operand o)) }
  | Compare (op, a, b) -> Bool (compare run op (operand a) (operand b))
  | Not o -> Bool (not (truth (operand o)))

(* {1 Statements} *)

(* The type of [fn], as the constant `&fn` has it. *)
let signature_of (fn : Core.fn) : Core.signature =
  {
    params =
      Iarray.of_list
        (List.map (fun (local : Core.local) -> local.slot.ty) fn.params);
    result = fn.result;
    is_variadic = false;
  }

let same_label (Core.Label a) (Core.Label b) = Int.equal a b

let matches value (constant : Core.constant) =
  match (value, constant) with
  | Integer { value; _ }, Integer_value { value = case; _ } ->
      Z.equal value case
  | Bool b, Bool_value case -> Bool.equal b case
  | ( ( Integer _ | Floating _ | Bool _ | Null | Function _ | Pointer _
      | Alignment _ | Parts _ | Union _ | Case _ | Filled _ ),
      _ ) ->
      failwith "a case of another type"

let rec stmts run frame list =
  let declared = ref [] in
  let declare (local : Core.local) value =
    declared := new_block run frame local value :: !declared
  in
  let rec go = function
    | [] -> Next
    | (s : Core.stmt) :: rest -> (
        count_step run;
        let control =
          try stmt run frame ~declare s.kind with
          | Stop problem ->
              raise (Failed_at { problem; at = s.span; inside = [] })
          | Callee_failed { problem; places } ->
              raise (Failed_at { problem; at = s.span; inside = places })
        in
        match control with
        | Next -> go rest
        | Breaking _ | Returning _ -> control)
  in
  let control = go list in
  List.iter (free run) !declared;
  control

and stmt run frame ~declare (kind : Core.stmt_kind) =
  match kind with
  | Declare (local, None) ->
      declare local (Filled Unset);
      Next
  | Declare (local, Some value) ->
      declare local (rvalue run frame value);
      Next
  | Assign (place, value) ->
      write run frame place (rvalue run frame value);
      Next
  | Read_volatile _ | Write_volatile _ -> stop Volatile
  | Call { result; callee; args } ->
      let called_as = Core_type.signature (Core_type.of_operand callee) in
      let callee = operand run frame callee in
      let args = List.map (operand run frame) args in
      let value = call_value run callee args ~called_as in
      Option.iter (fun local -> declare local value) result;
      Next
  | If { condition; then_; else_ } ->
      stmts run frame
        (if truth (operand run frame condition) then then_ else else_)
  | Loop { label; body } ->
      let rec turn () =
        match stmts run frame body with
        | Next ->
            count_step run;
            turn ()
        | Breaking left when same_label left label -> Next
        | (Breaking _ | Returning _) as control -> control
      in
      turn ()
  | Labeled (label, body) -> (
      match stmts run frame body with
      | Breaking left when same_label left label -> Next
      | control -> control)
  | Break label -> Breaking label
  | Switch { value; cases; default } ->
      let value = operand run frame value in
      let chosen =
        List.find_opt
          (fun (constants, _) -> List.exists (matches value) constants)
          cases
      in
      Breaking (match chosen with Some (_, label) -> label | None -> default)
  | Fail { failure = No_enumerator; _ } -> undefined No_enumerator
  | Fail { failure = No_case; _ } ->
      failwith "an enum with a value that it does not have"
  | Block list -> stmts run frame list
  | Return value -> Returning (operand run frame value)

and call_value run callee args ~called_as =
  match callee with
  | Function global -> (
      match run.find global with
      | Ok f ->
          if not (Core_type.signatures_compatible (signature_of f.fn) called_as)
          then stop Called_as_another_type;
          invoke run f args
      | Error stopped ->
          run.stopped <- Some stopped;
          raise Callee_stopped)
  | Null -> undefined Null_pointer
  | Integer _ | Floating _ | Bool _ | Pointer _ | Alignment _ | Parts _
  | Union _ | Case _ | Filled _ ->
      failwith "a call of what is not a function"

and invoke run f args =
  run.depth_left <- run.depth_left - 1;
  if run.depth_left < 0 then raise Out_of_depth;
  let value = invoke_body run f args in
  run.depth_left <- run.depth_left + 1;
  value

and invoke_body run { fn; declared_const } args =
  let declared_const =
    declared_const
    |> List.map (fun (local : Core.local) -> local.index)
    |> Indexes.of_list
  in
  let frame = { locals = Hashtbl.create 16; declared_const } in
  let params = List.map2 (new_block run frame) fn.params args in
  let control =
    try stmts run frame fn.body
    with Failed_at { problem; at; inside } ->
      let place = { function_ = fn.symbol; at } in
      raise (Callee_failed { problem; places = place :: inside })
  in
  List.iter (free run) params;
  match control with
  | Returning value -> value
  | Next -> Filled Zero
  | Breaking _ -> failwith "a `break` out of a function"

let default_steps = 1048576
let default_depth = 512

let call ~floating ~steps ~depth ~bodies ~find f args =
  let run =
    {
      memory = Hashtbl.create 16;
      next_block = 0;
      steps_left = steps;
      depth_left = depth;
      find;
      stopped = None;
      bodies;
      floating;
    }
  in
  match invoke run f args with
  | value -> Ok value
  | exception Callee_failed { problem; places } ->
      Error (Failed { problem; places })
  | exception Out_of_steps -> Error Too_many_steps
  | exception Out_of_depth -> Error Too_deep
  | exception Stack_overflow ->
      Error (Stack_full { nested = depth - run.depth_left })
  | exception Callee_stopped -> (
      match run.stopped with
      | Some stopped -> Error (Stopped stopped)
      | None -> failwith "a function that stopped with nothing")
