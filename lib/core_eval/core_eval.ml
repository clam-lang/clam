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
  | Text of { element : Integer.t; units : int list }
  | Nowhere

and step =
  | Field of int
  | Alternative of int
  | Payload of int
  | Element of { index : int; length : int }

type function_ = { fn : Core.fn; adts : Core.adt Body_id.Map.t }

type problem =
  | Undefined of Arithmetic.undefined
  | No_case
  | Unset_value
  | Freed
  | Reinterpreted
  | Inactive_member
  | Volatile
  | Writes_text
  | Not_constant

type identity = Defined_here | May_be_another

type 'stop failure =
  | Failed of { problem : problem; at : Source.Span.t }
  | Maybe_same_function of {
      left : Core.global;
      right : Core.global;
      at : Source.Span.t;
    }
  | Too_many_steps
  | Stopped of 'stop

(* Why an evaluation stops at a statement: a [problem], or two functions that
   may be one. *)
type stop = Problem of problem | Maybe_same of Core.global * Core.global

(* An evaluation stops by raising one of these, and [call] catches them. A
   [Stop] gets the span of the statement that it is raised in when it leaves
   that statement, which makes it a [Failed_at]. *)
exception Stop of stop
exception Failed_at of stop * Source.Span.t
exception Out_of_steps
exception Callee_stopped

let stop problem = raise (Stop (Problem problem))
let undefined undefined = stop (Undefined undefined)

type cell = { mutable value : value; mutable live : bool }
(** What a block holds, and whether it still exists. *)

type 'stop run = {
  memory : (block, cell) Hashtbl.t;
  mutable next_block : block;
  mutable steps_left : int;
  find : Core.global -> (function_, 'stop) result;
  identity : Core.global -> identity;
  mutable stopped : 'stop option;  (** what [find] gave, once it has failed *)
}

type frame = {
  locals : (int, block) Hashtbl.t;  (** by the index of the local *)
  adts : Core.adt Body_id.Map.t;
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

let new_block run value =
  let block = run.next_block in
  run.next_block <- block + 1;
  Hashtbl.replace run.memory block { value; live = true };
  block

let free run block = (Hashtbl.find run.memory block).live <- false

let live_cell run block =
  let cell = Hashtbl.find run.memory block in
  if cell.live then cell else stop Freed

(* {1 Numbers} *)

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
  | Payload _ :: _, Filled Unset -> stop Unset_value
  | _ :: _, _ -> failwith "a path into a value of another kind"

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
  | Payload _ :: _, Filled Unset -> stop Unset_value
  | _ :: _, _ -> failwith "a path into a value of another kind"

let value_at run target path =
  match (target, path) with
  | Local block, _ -> value_in (live_cell run block).value path
  | Text { element; units }, [ Element { index; length } ] ->
      in_bounds index ~length;
      let unit = List.nth_opt units index |> Option.value ~default:0 in
      Integer { ty = element; value = Z.of_int unit }
  | Text _, _ -> failwith "a path into a string literal that is not an index"
  | Nowhere, _ -> undefined Out_of_bounds

(* A value as it is read from a place of type [ty]: the zero of a number, and an
   error for one that was never set. An aggregate is read as it is. *)
let read (ty : Core.ty) value =
  match (value, ty) with
  | ( Filled Unset,
      (Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _) ) ->
      stop Unset_value
  | Filled Zero, Integer ty -> Integer { ty; value = Z.zero }
  | Filled Zero, Floating ty -> Floating { ty; value = Floating.zero }
  | Filled Zero, Bool -> Bool false
  | Filled Zero, (Pointer _ | Function_pointer _) -> Null
  | ( _,
      ( Integer _ | Floating _ | Bool | Pointer _ | Function_pointer _ | Void
      | Adt _ | Abstract _ | Array _ | Slice _ ) ) ->
      value

(* {1 Places} *)

let adt frame id =
  match Body_id.Map.find_opt id frame.adts with
  | Some { body; _ } -> body
  | None -> failwith "a struct that the function does not name"

(* The step to a member of what has the type [outer]. *)
let member_step frame (outer : Core.ty) index =
  match outer with
  | Adt id -> (
      match adt frame id with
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
      let length = List.length units + 1 in
      Pointer
        {
          target = Text { element; units };
          path = [ Element { index = 0; length } ];
          pointee = Integer element;
        }
  | Zero _ -> Filled Zero
  | Align_of ty -> Alignment ty

and index_of run frame : Core.index -> int = function
  | Index_constant { value; _ } -> Z.to_int value
  | Index_local local ->
      Z.to_int
        (int_of (load run frame { root = Local local; projections = [] }))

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
          at (path @ [ member_step frame slot.ty member.index ])
      | Tag ty -> Tag_of { target; path; ty }
      | Element index ->
          let length =
            match slot.ty with
            | Array { length; _ } -> length
            | _ -> failwith "an element of what is not an array"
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
      | Case { case; _ } -> Integer { ty; value = Z.of_int case }
      | Filled Zero -> Integer { ty; value = Z.zero }
      | Filled Unset -> stop Unset_value
      | Integer _ | Floating _ | Bool _ | Null | Function _ | Pointer _
      | Alignment _ | Parts _ | Union _ ->
          failwith "the tag of what is not an enum union")

and load run frame place =
  location_value run (locate run frame ~use:Access place)

let write run frame place value =
  match locate run frame ~use:Access place with
  | Part { target = Local block; path; _ } ->
      let cell = live_cell run block in
      cell.value <- with_value cell.value path value
  | Part { target = Text _; _ } -> stop Writes_text
  | Part { target = Nowhere; _ } -> undefined Out_of_bounds
  | Tag_of _ -> failwith "a write to a tag"

let address run frame place =
  match locate run frame ~use:Address place with
  | Part { target; path; slot } -> Pointer { target; path; pointee = slot.ty }
  | Tag_of _ -> failwith "the address of a tag"

(* {1 Steps} *)

(* How two pointers compare: as numbers if they point into one array, or only
   as not equal if they point to different objects. *)
type order = Ordered of int | Unequal

(* Whether [a] and [b] are one function: one symbol of Clam, or one name of C
   given the same way. *)
let same_function (a : Core.global) (b : Core.global) =
  match (a, b) with
  | Native a, Native b -> Symbol.equal a b
  | C_symbol a, C_symbol b
  | Header_function { name = a; _ }, Header_function { name = b; _ }
  | Header_variable { name = a; _ }, Header_variable { name = b; _ }
  | Header_macro a, Header_macro b ->
      String.equal a b
  | ( ( Native _ | C_symbol _ | Header_function _ | Header_variable _
      | Header_macro _ ),
      _ ) ->
      false

(* How the functions [f] and [g] compare. Two names of Clam can be one function
   until [Mono] has followed what a module type or a functor gives:

     module viewed : Getter = counter;    viewed::get is counter::get

   So two different names are known to be two functions only when the module
   defines both. *)
let function_order run f g =
  if same_function f g then Ordered 0
  else
    match (run.identity f, run.identity g) with
    | Defined_here, Defined_here -> Unequal
    | (Defined_here | May_be_another), (Defined_here | May_be_another) ->
        raise (Stop (Maybe_same (f, g)))

let pointer_order run a b =
  match (a, b) with
  | Null, Null -> Ordered 0
  | Function f, Function g -> function_order run f g
  | ( Pointer { target = Local x; path = p; _ },
      Pointer { target = Local y; path = q; _ } )
    when x = y -> (
      match (List.rev p, List.rev q) with
      | _ when p = q -> Ordered 0
      | Element { index = i; _ } :: p, Element { index = j; _ } :: q when p = q
        ->
          Ordered (Int.compare i j)
      | _ -> Unequal)
  | Pointer { target = Text _ | Nowhere; _ }, _
  | _, Pointer { target = Text _ | Nowhere; _ } ->
      stop Not_constant
  | (Null | Function _ | Pointer _), (Null | Function _ | Pointer _) -> Unequal
  | _ -> failwith "a comparison of a pointer with another value"

let compare run (op : Operator.compare) a b =
  match (a, b) with
  | Alignment _, _ | _, Alignment _ -> stop Not_constant
  | (Integer _ | Bool _), (Integer _ | Bool _) ->
      Operator.holds op (Z.compare (int_of a) (int_of b))
  | Floating { value = x; _ }, Floating { value = y; _ } ->
      Floating.compare op x y
  | _ -> (
      match (pointer_order run a b, op) with
      | Ordered order, _ -> Operator.holds op order
      | Unequal, Eq -> false
      | Unequal, Ne -> true
      | Unequal, (Lt | Gt | Le | Ge) -> stop Not_constant)

(* A cast of [value] to the type [into]. A pointer can be seen as
   one to the type of what it points to, or to `void`, and nothing else. *)
let cast (into : Core.ty) value =
  match (into, value) with
  | Integer ty, (Integer _ | Bool _) ->
      Integer { ty; value = Integer.wrap ty (int_of value) }
  | Floating ty, Floating { value; _ } ->
      Floating { ty; value = Floating.round ty value }
  | Floating ty, (Integer _ | Bool _) ->
      Floating { ty; value = Floating.of_integer ty (int_of value) }
  | Pointer { pointee; _ }, Alignment _ ->
      Pointer { target = Nowhere; path = []; pointee }
  | (Integer _ | Function_pointer _), Alignment _ -> stop Not_constant
  | (Pointer _ | Function_pointer _), Null -> Null
  | Pointer { pointee = Void; _ }, Pointer _ -> value
  | Pointer { pointee; _ }, Pointer pointer when pointer.pointee = pointee ->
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
  if fits then Integer { ty = Integer.size; value } else undefined Out_of_bounds

(* The indexes of the members of a struct that are not padding, which is what a
   [Make_struct] has a value for. *)
let struct_members frame (ty : Core.ty) =
  match ty with
  | Slice _ -> [ 0; 1 ]
  | Adt id -> (
      match adt frame id with
      | Struct decls ->
          decls
          |> List.mapi (fun i (decl : Core.member_decl) ->
              match decl with Whole _ | Bits _ -> Some i | Padding _ -> None)
          |> List.filter_map Fun.id
      | Union _ | Enum_union _ -> failwith "a struct of a union")
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Abstract _ | Array _ ->
      failwith "a struct of another type"

let parts values =
  let set = List.mapi (fun i value -> (i, value)) values |> Parts.of_list in
  Parts { set; rest = Zero }

let aggregate frame (values : value Core.aggregate) =
  match values with
  | Make_struct (ty, values) ->
      let set =
        List.combine (struct_members frame ty) values |> Parts.of_list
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
      Make_array { array with values = List.map f array.values }

let rvalue run frame (rvalue : Core.rvalue) =
  let operand = operand run frame in
  let int_operand o = int_of (operand o) in
  match rvalue with
  | Use o -> operand o
  | Address_of place -> address run frame place
  | Aggregate values -> aggregate frame (map_aggregate operand values)
  | Check_bound { kind; value; limit; _ } ->
      check_bound kind (int_operand value) (int_operand limit)
  | Cast (ty, o) -> cast ty (operand o)
  | In_range { ty; value; range; _ } ->
      let value = int_operand value in
      if Integer.is_in range value then Integer { ty; value }
      else undefined (Outside range)
  | Floating_to_integer { into; value; _ } ->
      let value =
        checked (Arithmetic.truncate into (floating_of (operand value)))
      in
      Integer { ty = into; value }
  | Assert_present { pointer; _ } -> (
      match operand pointer with
      | Null -> undefined Null_pointer
      | value -> value)
  | Arith { op; ty; lhs; rhs; _ } ->
      let a = int_operand lhs in
      let b = int_operand rhs in
      Integer { ty; value = checked (Arithmetic.integer ty op a b) }
  | Bit_not (ty, o) ->
      Integer { ty; value = Integer.wrap ty (Z.lognot (int_operand o)) }
  | Floating_arith { op; ty; lhs; rhs } ->
      let a = floating_of (operand lhs) in
      let b = floating_of (operand rhs) in
      Floating { ty; value = Floating.apply ty op a b }
  | Floating_negate (ty, o) ->
      Floating { ty; value = Floating.negate (floating_of (operand o)) }
  | Compare (op, a, b) -> Bool (compare run op (operand a) (operand b))
  | Not o -> Bool (not (truth (operand o)))

(* {1 Statements} *)

let same_label (Core.Label a) (Core.Label b) = Int.equal a b

let matches value (constant : Core.constant) =
  match (value, constant) with
  | Integer { value; _ }, Integer_value { value = case; _ } ->
      Z.equal value case
  | Bool b, Bool_value case -> Bool.equal b case
  | _ -> failwith "a case of another type"

let rec stmts run frame list =
  let declared = ref [] in
  let declare (local : Core.local) value =
    let block = new_block run value in
    Hashtbl.replace frame.locals local.index block;
    declared := block :: !declared
  in
  let rec go = function
    | [] -> Next
    | (s : Core.stmt) :: rest -> (
        count_step run;
        let control =
          try stmt run frame ~declare s.kind
          with Stop stop -> raise (Failed_at (stop, s.span))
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
      let callee = operand run frame callee in
      let args = List.map (operand run frame) args in
      let value = call_value run callee args in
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
  | Fail { failure = No_case; _ } -> stop No_case
  | Block list -> stmts run frame list
  | Return value -> Returning (operand run frame value)

and call_value run callee args =
  match callee with
  | Function global -> (
      match run.find global with
      | Ok f -> invoke run f args
      | Error stopped ->
          run.stopped <- Some stopped;
          raise Callee_stopped)
  | Null -> undefined Null_pointer
  | Integer _ | Floating _ | Bool _ | Pointer _ | Alignment _ | Parts _
  | Union _ | Case _ | Filled _ ->
      failwith "a call of what is not a function"

and invoke run { fn; adts } args =
  let frame = { locals = Hashtbl.create 16; adts } in
  let param (local : Core.local) value =
    let block = new_block run value in
    Hashtbl.replace frame.locals local.index block;
    block
  in
  let params = List.map2 param fn.params args in
  let control = stmts run frame fn.body in
  List.iter (free run) params;
  match control with
  | Returning value -> value
  | Next -> Filled Zero
  | Breaking _ -> failwith "a `break` out of a function"

let default_steps = 1048576

let call ~steps ~find ~identity f args =
  let run =
    {
      memory = Hashtbl.create 16;
      next_block = 0;
      steps_left = steps;
      find;
      identity;
      stopped = None;
    }
  in
  match invoke run f args with
  | value -> Ok value
  | exception Failed_at (Problem problem, at) -> Error (Failed { problem; at })
  | exception Failed_at (Maybe_same (left, right), at) ->
      Error (Maybe_same_function { left; right; at })
  | exception Out_of_steps -> Error Too_many_steps
  | exception Callee_stopped -> (
      match run.stopped with
      | Some stopped -> Error (Stopped stopped)
      | None -> failwith "a function that stopped with nothing")
