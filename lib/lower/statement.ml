module Build = Core_build
open Build
open Lower_type
open State
open Operation

(* A local with an initializer becomes two statements, as it is in scope in its
   own initializer:

   {v
     const int y = x;            int y;
                                 y = x;
   v}

   It is not `const` in Core, as the second statement would then not be allowed.
   `Check` has already seen to it that the program assigns nothing else to
   it. *)
let local st ({ symbol; slot = held; initializer_; span } : Typed.local) =
  let st = within st span in
  let ({ access; _ } as declared) : Core.slot = slot held in
  let slot = { declared with access = { access with constness = Mutable } } in
  let local =
    match access.constness with
    | Const -> bind_declared_const st symbol slot
    | Mutable -> bind st symbol slot
  in
  let* () = emit st.supply (Declare (local, None)) in
  match initializer_ with
  | None -> pure ()
  | Some e ->
      let* value = Expression.rvalue st e in
      write st (place_of_local local) value access.volatility

let locals st list =
  let+ _ = all (List.map (local st) list) in
  ()

(* The condition of a header, after what the header declares, as in
   `if (int n = a; n > 0)`. *)
let header st ({ declared; condition = c } : Typed.header) =
  let* () = locals st declared in
  Expression.condition st c

type union = {
  at : Core.place;  (** where it is, which a case can have a pointer into *)
  read_from : Core.place;
      (** what has its tag and payload: the same, or a copy if it is `volatile`,
          so that it is read once *)
}

type switched_on = {
  selector : Core.operand;
  union : union option;  (** what it is on, if that is an enum union *)
}

(* Where the enum union is that a `switch` is on. Its tag and its payload are
   read one after the other, so both must be read from one place.

   {v
     switch (s)          s itself
     switch ( *p)        the place that p points to, with p held
     switch (make(n))    a temporary with the result
   v}

   What is `volatile` is copied first, as two reads of it could be of different
   cases. A case that binds a pointer still points into the original. *)
let locate_union st (e : Typed.expr) =
  match e.kind with
  | Load { place = p; slot = { access = { volatility; _ }; _ } } -> (
      let* at = Expression.place st p in
      let* at = hold_place st.supply at in
      match volatility with
      | Stable -> pure { at; read_from = at }
      | Volatile ->
          let* copy = read st at volatility in
          let+ read_from = Build.place st.supply copy in
          { at; read_from })
  | _ ->
      let+ at = Expression.place_of_value st e in
      { at; read_from = at }

(* A `switch` is on the value itself, or on the tag of an enum union. *)
let switch_operand st ({ declared; condition = on } : Typed.header) =
  let* () = locals st declared in
  match on.ty with
  | Enum_union _ ->
      let+ union = locate_union st on in
      let tag = Core.Tag (tag_of st on.ty) in
      { selector = Load (project union.read_from [ tag ]); union = Some union }
  | _ ->
      let+ selector = Expression.operand st on in
      { selector; union = None }

(* The place on the left is found first, then the right side is evaluated, then
   it is stored. A compound assignment also reads the place before the right
   side is evaluated:

   {v
     int next(int* n) {
         *n += 1;
         return *n;
     }
     int f(int x) {
         x += next(&x);
         return x;
     }

     int %4 = x;             the old value, held as the right side writes
     int* %2 = &x;           the right side
     int %3 = next(%2);
     x = %4 + %3;
   v}

   If nothing on the right writes, there is nothing to hold, and `x += y` is
   just `x = x + y;`. *)
let assign st
    ({ place = target; slot = { access = { volatility; _ }; _ } } :
      Typed.accessed) compound (value : Typed.expr) =
  let hold_target = hold_place st.supply in
  match (compound : Typed.compound option) with
  | None ->
      let place = Expression.place st target in
      let right = Expression.rvalue st value in
      let* place, right = both ~hold:hold_target place right in
      write st place right volatility
  | Some { op; at; target_ty; computed_in } ->
      let place = Expression.place st target in
      let right = Expression.operand st value in
      let* place = hold_if_writes ~later:right hold_target place in
      let old =
        let* old = read st place volatility in
        let* old = convert st ~from:target_ty ~into:computed_in (use old) ~at in
        Build.operand st.supply old
      in
      let* old, right = both ~hold:(hold st.supply) old right in
      let result = arith st computed_in op old right ~at in
      let* changed = stored st target target_ty ~computed_in result ~at in
      write st place changed volatility

(* Where `break` and `continue` lead. [Check] gives each loop and `switch` a
   label, and a `Typed.Break` or `Typed.Continue` says which one it is for. A
   map from those labels to the ones of Core is passed inwards. *)

module Labels = Map.Make (Int)

type exits = { leave : Core.label; continue : Core.label option }
(** [continue] is [None] for a `switch`. *)

let find (Typed.Label label) exits =
  match Labels.find_opt label exits with
  | Some found -> found
  | None -> failwith "a label that is not around its use"

let add (Typed.Label label) found exits = Labels.add label found exits

let continue label exits =
  match (find label exits).continue with
  | Some label -> label
  | None -> failwith "a `continue` of a `switch`"

(* The test of a loop, `if (%5) {} else { break l3; }`. *)
let leave_unless st label condition =
  stmts
    (let* condition = condition in
     if_ st.supply condition ~then_:(pure ())
       ~else_:(emit st.supply (Break label)))

type clause = {
  entry : Core.label;  (** of the block that the body comes after *)
  cases : Typed.case list;
  declared : Core.stmt list;  (** what lasts until the end of the `switch` *)
  body : Core.stmt list;
}
(** A clause of a `switch`. *)

let has_default { cases; _ } =
  List.exists
    (function Typed.Default -> true | Value _ | Case _ -> false)
    cases

let rec stmt st exits ({ kind; span } : Typed.stmt) : Core.stmt list =
  let st = within st span in
  match kind with
  | Local l -> Build.stmts (local st l)
  | Assign { target; compound; value } ->
      Build.stmts (assign st target compound value)
  | Expr e -> Build.stmts (Expression.effects st e)
  | Return { value = None; deferred } ->
      stmts st exits deferred @ [ made st (Return (Constant Constant.nothing)) ]
  | Return { value = Some e; deferred } -> return_value st exits e deferred
  | Block body -> Block.block_if_declares st (stmts st exits body)
  | If { header; then_; else_ } ->
      let leave = label st.supply in
      Block.block_if_declares st
        (Block.labeled_if_left st leave
           (chain st exits leave header then_ else_))
  | While { label; header = h; body } ->
      let before leave = leave_unless st leave (header st h) in
      loop st exits label ~before ~body ~after:(fun _ -> [])
  | Do { label; body; condition = c } ->
      let after leave = leave_unless st leave (Expression.condition st c) in
      loop st exits label ~before:(fun _ -> []) ~body ~after
  | For { label; init; condition = c; step; body } ->
      let init = stmts st exits init in
      let before leave =
        match c with
        | None -> []
        | Some c -> leave_unless st leave (Expression.condition st c)
      in
      let after _ = stmts st exits step in
      Block.block_if_declares st
        (init @ loop st exits label ~before ~body ~after)
  | Loop { label; body } ->
      let nothing _ = [] in
      loop st exits label ~before:nothing ~body ~after:nothing
  | Switch { label; header = h; clauses; otherwise } ->
      [ switch st exits label h clauses otherwise ]
  | Break label -> [ made st (Break (find label exits).leave) ]
  | Continue label -> [ made st (Break (continue label exits)) ]
  | Invalid_stmt -> failwith "a statement that was reported reached Lower"

and stmts st exits list = List.concat_map (stmt st exits) list

(* An `if` and each `else if` after it come one after another in a block, which
   an arm leaves at its end:

   {v
     int sign(int n) {               int sign(int n) {
         int s;                        int s;
                                       l2: {
                                         bool %3 = n > 0;
         if (n > 0) {                    if (%3) {
             s = 1;                        s = 1;
                                           break l2;
                                         }
                                         bool %4 = n < 0;
         } else if (n < 0) {             if (%4) {
             s = -1;                       s = -1;
         } else {                        } else {
             s = 0;                        s = 0;
         }                               }
                                       }
         return s;                     return s;
     }                               }
   v}

   The condition of the `else if` needs a statement of its own, %4, which must
   only run if the first condition fails. The other way to do that is to nest
   the second [If] in the `else` of the first. A long chain would then be nested
   deeper than a C compiler takes. *)
and chain st exits leave h then_ else_ : Core.stmt list =
  let condition = header st h in
  let then_ = Block.unwrap_last_block (stmts st exits then_) in
  let choose then_ else_ =
    Build.stmts
      (let* condition = condition in
       emit st.supply (If { condition; then_; else_ }))
  in
  match else_ with
  | [ { Typed.kind = If { header; then_ = next; else_ }; span } ] ->
      let rest = chain (within st span) exits leave header next else_ in
      choose (Block.leaving st leave then_) [] @ rest
  | _ -> choose then_ (Block.unwrap_last_block (stmts st exits else_))

(* The value is computed, then what is deferred runs, then the function returns.
   What is deferred can change what the value was read from, so the value is
   held:

   {v
     int f() {                       int f() {
         int n = 1;                    int n;
                                       n = 1;
         defer n = 0;                  int %1 = n;
         return n;                     n = 0;
     }                                 return %1;
                                     }
   v}

   [Check] has found out what is deferred where. The rest of its work on `defer`
   is done by then: at a `break`, a `continue` and the end of a block, the
   deferred statements are already there. *)
and return_value st exits e deferred =
  let returned =
    let value = Expression.operand st e in
    let deferred = of_stmts (stmts st exits deferred) in
    let* value, () = both ~hold:(hold st.supply) value deferred in
    emit st.supply (Return value)
  in
  Build.stmts returned

(* Every loop has this shape. [before] and [after] are what an iteration does
   around the body, given the label that leaves the loop:

   {v
                             before          after
     while (c) body          test c          -
     do body while (c);      -               test c
     for (i; c; s) body      test c          s
     loop body               -               -

     +---> leave: loop {
     |       before     ------- c fails: break leave ----+
     |       continue: {                                 |
     |         body     ------- break leave -------------+
     |                  --+                              |
     |       }            | break continue               |
     |       after     <--+                              |
     +---- }                                             |
           what comes next  <----------------------------+
   v}

   A `continue` of the program breaks out of the block around the body, so that
   [after] still runs. The block is left out if there is no `continue`.

   What [before] and [after] declare without a value is declared in front of the
   loop. The array of a slice literal in the step of a `for` then lasts into the
   next iteration, as in C. *)
and loop st exits around ~before ~body ~after : Core.stmt list =
  let leave = label st.supply in
  let continue = label st.supply in
  let before_declared, before = hoisted (before leave) in
  let exits = add around { leave; continue = Some continue } exits in
  let body = Block.labeled_if_left st continue (stmts st exits body) in
  let after_declared, after = hoisted (after leave) in
  before_declared @ after_declared
  @ [
      made st
        (Loop
           {
             label = leave;
             body = Block.unwrap_last_block (before @ body @ after);
           });
    ]

(* A [Core.Switch] has no bodies: it only picks a label to break to. The bodies
   come after it, each behind the end of the block that leads to it. Without the
   statements for `r` around it:

   {v
     int f(int n) {                    l2: {                     leave
         int r = 0;                      l5: {                   third
         switch (n) {                      l4: {                 second
             case 0:                         l3: {               first
                 r = 1;                        switch (n) {
                 [[fallthrough]];                case 0: break l3;
             case 1:                             case 1: break l4;
                 r += 2;                         default: break l5;
                 break;                        }
             default:                        }
                 r = 9;                      r = 1;
         }                                 }
         return r;                         r = r + 2;
     }                                     break l2;
                                         }
                                         r = 9;
                                       }
   v}

   A `break l3` goes to just after the block l3, which is where the first body
   starts. That body ends at the end of l4, where the second one starts, so
   falling through needs nothing. A `break` of the program is a `break l2`.

   If no clause is the default, what matches nothing breaks to [leave]. For an
   enum whose enumerators all have a case it must not happen, so there is one
   more block, inside the others, with a check that fails after it (see
   {!Block.or_fail}).

   What a body declares without a value is declared at the start of [leave], as
   in C it lasts until the end of the `switch`. A pointer to it is still good in
   the next body. *)
and switch st exits around h clauses otherwise : Core.stmt =
  let leave = label st.supply in
  let exits = add around { leave; continue = None } exits in
  let on = switch_operand st h in
  let { selector; union } = value on in
  let first =
    Build.stmts
      (let+ _ = on in
       ())
  in
  let clauses =
    List.map
      (fun ({ cases; bound; body } : Typed.clause) ->
        let entry = label st.supply in
        let bound =
          Option.fold bound ~none:[] ~some:(fun bound ->
              Build.stmts (bind_payload st union bound))
        in
        let declared, body = hoisted (stmts st exits body) in
        {
          entry;
          cases;
          declared;
          body = Block.block_if_declares st (bound @ body);
        })
      clauses
  in
  let default, unmatched =
    match (List.find_opt has_default clauses, otherwise) with
    | Some { entry; _ }, _ -> (entry, None)
    | None, Nothing -> (leave, None)
    | None, Impossible at ->
        let unmatched = label st.supply in
        (unmatched, Some at)
  in
  let dispatch : Core.stmt_kind =
    Switch
      {
        value = selector;
        cases =
          clauses
          |> List.map (fun { entry; cases; _ } ->
              (constants st h.condition.ty cases, entry))
          |> List.filter (fun (constants, _) -> not (List.is_empty constants));
        default;
      }
  in
  let dispatched =
    match unmatched with
    | None -> [ made st dispatch ]
    | Some at -> Block.or_fail st default dispatch No_case ~at
  in
  let enter inner { entry; body; _ } =
    made st (Labeled (entry, inner)) :: body
  in
  let declared = List.concat_map (fun { declared; _ } -> declared) clauses in
  made st
    (Labeled (leave, first @ declared @ List.fold ~init:dispatched enter clauses))

(* The variable for what the case holds, which its body starts with:

   {v
     case .side(n):       int n = s.side;           a copy
     case .side( *n):     int* n = &%8->side;       a pointer into the original
   v} *)
and bind_payload st union ({ symbol; case; ty = t; by } : Typed.bound) =
  let payload_of place = member_place st place case in
  let ty = ty t in
  let* value =
    match (union, by) with
    | Some { read_from; _ }, Copy -> pure (use (Load (payload_of read_from)))
    | Some { at; _ }, Pointer_to -> address_of st (payload_of at) ~as_:ty
    | None, _ -> failwith "a payload of what is not an enum union"
  in
  emit st.supply
    (Declare (bind st symbol (Core_type.unqualified ty), Some value))

and constants st t cases =
  cases
  |> List.filter_map (function
    | Typed.Value value -> Some (Constant.case_value value)
    | Case { index; _ } ->
        Some (Integer_value { ty = tag_of st t; value = Z.of_int index })
    | Default -> None)

let body st body = Block.unwrap_last_block (stmts st Labels.empty body)
