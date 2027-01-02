(* The laws of [Ty.is_subtype], on random types. Two that are made apart are
   hardly ever related, so each next type is the last one with a few changes:

     int(alignas(16) int*?, int(int* )* )*
     int(alignas(16) int*, int(int* )* )*         the first, without its `?`
     int(alignas(16) int*, int(int*?)* )*         the second, with another `?`

   Each is made for [Ty] and for [Core_type], whose rule is written apart. *)

type random = Random.State.t

type t =
  | Number of Integer.t
  | Object of pointer
  | Function of { params : t list; result : t; may_be_null : bool }
  | Slice of pointer
  | Array of t

and pointer = {
  pointee : t;
  is_const : bool;
  alignment : Qualifier.alignment;
  is_restrict : bool;
  may_be_null : bool;
}

let one_of (random : random) choices =
  choices.(Random.State.int random (Array.length choices))

let happens (random : random) ~percent = Random.State.int random 100 < percent
let alignments : Qualifier.alignment array = [| Less 1; Own; More 16 |]

(* What can change in a type while it stays one that is almost the same. *)
let rec changed random ~percent ty =
  let inside = changed random ~percent in
  let flipped is = if happens random ~percent then not is else is in
  let changed_pointer { pointee; is_const; alignment; is_restrict; may_be_null }
      =
    {
      pointee = inside pointee;
      (* These two are the same for a subtype, so they change less often. *)
      is_const =
        (if happens random ~percent:(percent / 4) then not is_const
         else is_const);
      alignment =
        (if happens random ~percent then one_of random alignments else alignment);
      is_restrict = flipped is_restrict;
      may_be_null = flipped may_be_null;
    }
  in
  match ty with
  | Number _ -> ty
  | Object pointer -> Object (changed_pointer pointer)
  | Slice pointer -> Slice (changed_pointer pointer)
  | Array element -> Array (inside element)
  | Function { params; result; may_be_null } ->
      Function
        {
          params = List.map inside params;
          result = inside result;
          may_be_null = flipped may_be_null;
        }

let rec made random ~depth =
  let inside () = made random ~depth:(depth - 1) in
  let pointer () =
    {
      pointee = inside ();
      is_const = happens random ~percent:20;
      alignment = one_of random alignments;
      is_restrict = happens random ~percent:30;
      may_be_null = happens random ~percent:50;
    }
  in
  if depth = 0 then Number (one_of random [| Integer.int; Integer.size |])
  else
    match Random.State.int random 10 with
    | 0 -> Number Integer.int
    | 1 -> Slice (pointer ())
    | 2 -> Array (inside ())
    | 3 | 4 | 5 -> Object (pointer ())
    | _ ->
        Function
          {
            params = List.init (Random.State.int random 3) (fun _ -> inside ());
            result = inside ();
            may_be_null = happens random ~percent:50;
          }

let rec never_null = function
  | Number _ as ty -> ty
  | Object pointer -> Object (pointer_never_null pointer)
  | Slice pointer -> Slice (pointer_never_null pointer)
  | Array element -> Array (never_null element)
  | Function { params; result; may_be_null = _ } ->
      Function
        {
          params = List.map never_null params;
          result = never_null result;
          may_be_null = false;
        }

and pointer_never_null pointer =
  { pointer with pointee = never_null pointer.pointee; may_be_null = false }

let access is_const =
  if is_const then Qualifier.read_only else Qualifier.full_access

let aliasing is_restrict : Qualifier.aliasing =
  if is_restrict then Restrict else May_alias

let rec to_ty ty : Ty.t =
  let optional may_be_null ty : Ty.t =
    if may_be_null then Optional ty else ty
  in
  match ty with
  | Number ty -> Integer ty
  | Object { pointee; is_const; alignment; is_restrict; may_be_null } ->
      Pointer
        {
          pointee = to_ty pointee;
          access = access is_const;
          alignment;
          aliasing = aliasing is_restrict;
        }
      |> optional may_be_null
  | Slice { pointee; is_const; alignment; _ } ->
      Slice { element = to_ty pointee; access = access is_const; alignment }
  | Array element -> Array { element = to_ty element; length = 2 }
  | Function { params; result; may_be_null } ->
      let params = List.map to_ty params |> Iarray.of_list in
      (* The type of a result has no `restrict` of its own. *)
      let result = Ty.drop_outer_restrict (to_ty result) in
      Ty.mutable_ (Function { params; result; is_variadic = false })
      |> Ty.pointer_to |> optional may_be_null

let rec to_core ty : Core.ty =
  match ty with
  | Number ty -> Integer ty
  | Object { pointee; is_const; alignment; is_restrict; may_be_null = _ } ->
      Pointer
        {
          pointee = to_core pointee;
          access = access is_const;
          alignment;
          aliasing = aliasing is_restrict;
        }
  | Slice { pointee; is_const; alignment; _ } ->
      Slice { element = to_core pointee; access = access is_const; alignment }
  | Array element -> Array { element = to_core element; length = 2 }
  | Function { params; result; may_be_null = _ } ->
      let params = List.map to_core params |> Iarray.of_list in
      let result = Core_type.drop_outer_restrict (to_core result) in
      Function_pointer { params; result; is_variadic = false }

(* Three types, each with a few changes to the one before. *)
let three random =
  let a = made random ~depth:(1 + Random.State.int random 4) in
  let b = changed random ~percent:15 a in
  (a, b, changed random ~percent:15 b)

let each_of_many check =
  let random = Random.State.make [| 20270102 |] in
  for _ = 1 to 20_000 do
    check (three random)
  done

let show = Format.asprintf "%a" Ty.pp

(* A law that says nothing about any of the types would hold too. *)
let print_reached count ~at_least =
  print_endline (if count >= at_least then "reached often" else "too rare")

let%expect_test "a type is a subtype of itself" =
  each_of_many (fun (a, _, _) ->
      let a = to_ty a in
      if not (Ty.is_subtype a a) then print_endline (show a));
  [%expect {||}]

let%expect_test "a subtype of a subtype is a subtype" =
  let chains = ref 0 in
  each_of_many (fun (a, b, c) ->
      let a = to_ty a and b = to_ty b and c = to_ty c in
      if Ty.is_subtype a b && Ty.is_subtype b c then (
        if not (Ty.agrees a b || Ty.agrees b c) then incr chains;
        if not (Ty.is_subtype a c) then
          Format.printf "%s, %s, %s@." (show a) (show b) (show c)));
  print_reached !chains ~at_least:100;
  [%expect {| reached often |}]

let%expect_test "two types that are subtypes of each other are the same" =
  let one_way = ref 0 in
  each_of_many (fun (a, b, _) ->
      let a = to_ty a and b = to_ty b in
      match (Ty.is_subtype a b, Ty.is_subtype b a) with
      | true, true ->
          if not (Ty.agrees a b) then Format.printf "%s, %s@." (show a) (show b)
      | true, false | false, true -> incr one_way
      | false, false -> ());
  print_reached !one_way ~at_least:1000;
  [%expect {| reached often |}]

let%expect_test "a value converts to each supertype of its type" =
  each_of_many (fun (a, b, _) ->
      let a = to_ty a and b = to_ty b in
      if
        Ty.is_subtype a b
        && not (Ty.agrees a b || Ty.coerces ~from:(Ty.mutable_ a) ~into:b)
      then Format.printf "%s, %s@." (show a) (show b));
  [%expect {||}]

let%expect_test "the rule of Core is the same where nothing is null" =
  let related = ref 0 and unrelated = ref 0 in
  let signature (ty : Core.ty) =
    match ty with Function_pointer signature -> Some signature | _ -> None
  in
  each_of_many (fun (a, b, _) ->
      let a = never_null a and b = never_null b in
      match (signature (to_core a), signature (to_core b)) with
      | Some core_a, Some core_b ->
          let in_clam = Ty.is_subtype (to_ty a) (to_ty b) in
          if not (Ty.agrees (to_ty a) (to_ty b)) then
            incr (if in_clam then related else unrelated);
          if in_clam <> Core_type.is_subsignature core_a core_b then
            Format.printf "%s, %s@." (show (to_ty a)) (show (to_ty b));
          (* And C has one type for both. *)
          if in_clam && not (Core_type.signatures_compatible core_a core_b) then
            Format.printf "not in C: %s, %s@." (show (to_ty a)) (show (to_ty b))
      | _, _ -> ());
  print_reached !related ~at_least:300;
  print_reached !unrelated ~at_least:500;
  [%expect {|
    reached often
    reached often
    |}]
