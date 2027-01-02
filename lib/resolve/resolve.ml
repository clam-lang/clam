open Ast
module Diagnostic = Source.Diagnostic
module Diagnostics = Source.Diagnostics
module Span = Source.Span
module Names = String.Map

(* Within one file, where a name starts identifies it. *)

(* A name of what a function declares, for an editor. *)
type noted = Declares of Span.t * Symbol.t | Uses of Span.t * Symbol.t

(* What [run] finds. It is filled in while one file is resolved, and does not
   change after [finish]: the type is abstract, and only [define],
   [record_use], [record_local_use], [note_path] and [next_symbol] change it. A
   field that changes in place costs nothing at each name, where an immutable
   record was copied at each. *)
type t = {
  origin : Symbol.Body_id.origin;  (** of the file *)
  mutable definitions : Symbol.t Source.Offset.Map.t;
  mutable uses : Symbol.t Source.Offset.Map.t;
  mutable noted : noted list;  (** the last that was met first *)
  mutable paths : Named.path_looked_up list;
      (** those looked up in the module, the last that was met first *)
  mutable deprecated : Named.deprecated Symbol.Map.t;
      (** the symbols of [definitions] with the attribute *)
  mutable next_index : int;
}

let resolving origin ~next_index =
  {
    origin;
    definitions = Source.Offset.Map.empty;
    uses = Source.Offset.Map.empty;
    noted = [];
    paths = [];
    deprecated = Symbol.Map.empty;
    next_index;
  }

let next_index t = t.next_index
let origin t = t.origin

type state = {
  module_ : Modules.t;
  loaded : Modules.Loaded.t;
  resolved : t;  (** of the whole file *)
  diagnostics : Diagnostics.t;
}

let start ~loaded module_ origin ~next_index =
  {
    module_;
    loaded;
    resolved = resolving origin ~next_index;
    diagnostics = Diagnostics.create ();
  }

let finish st = (st.resolved, Diagnostics.to_list st.diagnostics)

type scope = {
  locals : Symbol.t Names.t;
  block : Span.t Names.t;  (** those the innermost block declares *)
  other_cases : Span.t Names.t;
      (** those that an earlier case of a `switch` around declares *)
}
(** What a function's names stand for at one point of it. At the `return` in

    {v int f(int a) { int x = a; { int x = x; return x; } } v}

    [locals] has `a` and the inner `x`, which has taken the place of the outer
    one, and [block] has only the inner `x`. [block] is for finding a name that
    is declared twice in one block, and has where each is.

    A scope does not change. A declaration gives a new one, and the old one is
    still there for what comes after the block. *)

let outside_functions =
  { locals = Names.empty; block = Names.empty; other_cases = Names.empty }

let enter scope = { scope with block = Names.empty }
let report st = Diagnostics.report st.diagnostics
let report_at st = Diagnostics.report_at st.diagnostics

let not_implemented st node what =
  report_at st (span node) (fun span -> Diagnostic.not_implemented span what)

let not_implemented_expr st expr what =
  report_at st (expr_span expr) (fun span ->
      Diagnostic.not_implemented span what)

(* Diagnostics *)

let declared_twice name span ~earlier =
  Diagnostic.redeclared ~what:"name" name span ~earlier

let declared_in_another_case name span ~earlier =
  Diagnostic.error span ~label:"not in scope in this case"
    ~related:[ (earlier, "declared in this case") ]
    ~notes:
      [
        Note "each case of a `switch` is its own scope";
        Help
          (Format.asprintf "declare `%s` before the `switch` to share it" name);
      ]
    (Format.asprintf "cannot use `%s` from another case of the `switch`" name)

(* Definitions and uses *)

let next_symbol st name =
  let index = st.resolved.next_index in
  st.resolved.next_index <- index + 1;
  Symbol.in_function (Modules.id st.module_) st.resolved.origin ~index name

let define st (span : Span.t) symbol =
  let resolved = st.resolved in
  resolved.definitions <-
    Source.Offset.Map.add span.start symbol resolved.definitions;
  resolved.noted <- Declares (span, symbol) :: resolved.noted

let record_use st (span : Span.t) symbol =
  st.resolved.uses <- Source.Offset.Map.add span.start symbol st.resolved.uses

(* A use of what a function declares, which an editor looks up by its name. *)
let record_local_use st span symbol =
  record_use st span symbol;
  st.resolved.noted <- Uses (span, symbol) :: st.resolved.noted

let note_deprecated st symbol (kind : Modules.entity_kind) attributes =
  Attributes.deprecated attributes
  |> Option.iter (fun says ->
      let deprecated : Named.deprecated =
        { name = Symbol.name symbol; kind = Entity kind; says }
      in
      st.resolved.deprecated <-
        Symbol.Map.add symbol deprecated st.resolved.deprecated)

(* The scope after a declaration of [name], a [kind] with the [attributes], which
   gets a new symbol. *)
let bind_name st scope name span ~kind ~attributes =
  Names.find_opt name scope.block
  |> Option.iter (fun earlier -> report st (declared_twice name span ~earlier));
  let symbol = next_symbol st name in
  define st span symbol;
  note_deprecated st symbol kind attributes;
  {
    locals = Names.add name symbol scope.locals;
    block = Names.add name span scope.block;
    other_cases = Names.remove name scope.other_cases;
  }

let bind st scope (token : Token.t option) ~kind ~attributes =
  match token with
  | None -> scope
  | Some token -> (
      match Token.name token with
      | None -> scope
      | Some name -> bind_name st scope name token.span ~kind ~attributes)

(* Paths *)

(* A path, for an editor. *)
let note_path st looked_up =
  st.resolved.paths <- Named.note_path looked_up st.resolved.paths

let record_found st p (looked_up : _ Modules.looked_up) =
  note_path st looked_up;
  match (looked_up.found, span p) with
  | Ok (Some ({ symbol; _ } : Modules.entity)), Some span ->
      record_use st span symbol
  | Ok _, _ -> ()
  | Error diagnostic, _ -> report st diagnostic

let in_module st p =
  Modules.lookup ~loaded:st.loaded p st.module_ |> record_found st p

let tag st node =
  Ty_tag.path node
  |> Option.iter (fun p ->
      Modules.lookup_tag ~loaded:st.loaded node st.module_ |> record_found st p)

(* A path of one name can be a local's. *)
let path st scope p =
  let name =
    match Path.segments p with [ token ] -> Token.name token | _ -> None
  in
  let find names =
    Option.and_then (fun name -> Names.find_opt name names) name
  in
  match (name, find scope.other_cases, find scope.locals, span p) with
  | Some name, Some earlier, _, Some span ->
      report st (declared_in_another_case name span ~earlier)
  | _, _, Some symbol, Some span -> record_local_use st span symbol
  | _ -> in_module st p

(* Types: the names in them, also in their lengths, the widths of their
   bit-fields and the values of their enumerators. [Interface.Elaborate] reports
   what a type must not be. As in C, an enumerator is in scope from the end of
   its own declaration, and in the rest of the declaration that writes it:

     enum { A = 1, B = A * 2 }[(int)B] pair;   `B` in `[(int)B]` is the enumerator

   So each function gives the scope after the type, with its enumerators. Those
   of a parameter in a function type are not declared outside it. *)

let rec ty st scope = function
  | Ty_specifier (Spec_name name) ->
      Option.iter (path st scope) (Ty_name.path name);
      scope
  | Ty_specifier (Spec_struct s) -> members st scope (Ty_struct.members s)
  | Ty_specifier (Spec_enum_union u) ->
      members st scope (Ty_enum_union.members u)
  | Ty_specifier (Spec_enum e) -> enum st scope e
  | Ty_specifier (Spec_tag node) ->
      tag st node;
      scope
  | Ty_specifier (Spec_basic _ | Spec_typeof _ | Spec_error _) -> scope
  | Ty_array { elem; length; _ } -> (
      let scope = ty st scope elem in
      match length with
      | Length e ->
          expr st scope e;
          scope
      | Length_inferred -> scope)
  | Ty_qualified { ty = inner; _ }
  | Ty_pointer { pointee = inner; _ }
  | Ty_optional { inner; _ }
  | Ty_slice { elem = inner; _ } ->
      ty st scope inner
  | Ty_function { suffix; result } ->
      let scope = ty st scope result in
      Fn_suffix.params suffix
      |> List.iter (fun p -> Option.iter (in_type st scope) (Param.ty p));
      scope

and members st scope list = List.fold ~init:scope (member st) list

and member st scope = function
  | Member_declaration m ->
      let scope = type_opt st scope (Member.ty m) in
      Member.declarators m
      |> List.iter (fun declarator ->
          Option.iter (expr st scope) (Member_declarator.width declarator));
      scope
  | Member_static_assert _ | Member_error _ -> scope

and enum st scope e =
  Option.iter (in_type st scope) (Ty_enum.underlying e);
  Ty_enum.enumerators e
  |> List.fold ~init:scope (fun scope enumerator ->
      Option.iter (expr st scope) (Enumerator.value enumerator);
      bind st scope
        (Enumerator.name enumerator)
        ~kind:Constant
        ~attributes:(Enumerator.attributes enumerator))

and type_ st scope t =
  Option.fold ~none:scope ~some:(ty st scope) (Type.structure t)

and type_opt st scope t = Option.fold ~none:scope ~some:(type_ st scope) t

(* A type whose enumerators are not declared where it is written. *)
and in_type st scope t = ignore (type_ st scope t)

(* Expressions *)

and expr st scope e =
  let sub = Option.iter (expr st scope) in
  match e with
  | Expr_lit _ | Expr_error _ -> ()
  | Expr_path p -> expr_path st scope p
  | Expr_paren e -> sub (Expr_paren.inner e)
  | Expr_prefix e -> sub (Expr_prefix.operand e)
  | Expr_postfix e -> sub (Expr_postfix.operand e)
  | Expr_binary e ->
      sub (Expr_binary.lhs e);
      sub (Expr_binary.rhs e)
  | Expr_cond e ->
      sub (Expr_cond.condition e);
      sub (Expr_cond.then_ e);
      sub (Expr_cond.else_ e)
  | Expr_call e ->
      sub (Expr_call.callee e);
      List.iter (expr st scope) (Expr_call.args e)
  | Expr_index e ->
      sub (Expr_index.base e);
      sub (Expr_index.index e)
  | Expr_member e -> sub (Expr_member.base e)
  | Expr_slice e ->
      sub (Expr_slice.base e);
      sub (Expr_slice.low e);
      sub (Expr_slice.high e)
  | Expr_sizeof _ -> not_implemented_expr st e "`sizeof` is"
  | Expr_alignof _ -> not_implemented_expr st e "`alignof` is"
  | Expr_compound e ->
      Option.iter (operand st scope) (Expr_compound.ty e);
      Option.iter (braced st scope) (Expr_compound.initializer_ e)
  | Expr_cast e ->
      Option.iter (operand st scope) (Expr_cast.ty e);
      sub (Expr_cast.operand e)
  | Expr_macro m -> macro st scope e m
  | Expr_braced e -> braced st scope e

and braced st scope e =
  Expr_braced.items e
  |> List.iter (fun item ->
      List.iter (designator st scope) (Init_item.designators item);
      Option.iter (expr st scope) (Init_item.value item))

and designator st scope d =
  match Designator.designation d with
  | Some (Designate_index e) -> expr st scope e
  | Some (Designate_member _) | None -> ()

and macro st scope e m =
  match (Macro.conversion m, Expr_macro.arguments m) with
  | Some _, Arguments arguments -> List.iter (operand st scope) arguments
  | Some _, (No_arguments | String_argument _) -> ()
  | None, _ -> not_implemented_expr st e "this macro is"

and operand st scope = function
  | Operand_type t -> in_type st scope t
  | Operand_type_or_expr e ->
      Option.iter (expr st scope) (Type_or_expr.as_expr e)
  | Operand_expr e -> expr st scope e

and expr_path st scope p =
  match Expr_path.type_args p with
  | Some _ -> not_implemented st p "type arguments are"
  | None -> Option.iter (path st scope) (Expr_path.path p)

let expr_opt st scope = Option.iter (expr st scope)

(* Statements *)

let local_specifier st (token : Token.t) =
  match token.kind with
  | Auto | Constexpr -> ()
  | kind ->
      report st
        (Diagnostic.not_implemented token.span
           (Format.asprintf "`%a` in a function is" Token.pp_kind kind))

(* Those that cannot be together are one mistake, so nothing more is said about
   each of them. *)
let local_specifiers st decl =
  match Modules.Storage_classes.of_variables decl with
  | Wrong error -> report st error
  | Syntax_error -> ()
  | Fit_together ->
      List.iter (local_specifier st) (Var_decl.storage_specifiers decl)

(* As in C23, a variable is in scope in its own initializer, unless its type is
   inferred from it. *)
let inferred_variable st ~attributes scope v =
  expr_opt st scope (Variable.initializer_ v);
  bind st scope (Variable.name v) ~kind:Variable ~attributes

let variable st ~attributes scope v =
  let scope = bind st scope (Variable.name v) ~kind:Variable ~attributes in
  expr_opt st scope (Variable.initializer_ v);
  scope

let local_variables st scope decl =
  let scope = type_opt st scope (Var_decl.ty decl) in
  local_specifiers st decl;
  let variable =
    match Var_decl.ty decl with Some _ -> variable | None -> inferred_variable
  in
  Var_decl.variables decl
  |> List.fold ~init:scope (variable st ~attributes:(Var_decl.attributes decl))

(* A type is in scope in its own definition. *)
let local_type st scope decl =
  match (Type_def.type_params decl, Type_def.ty decl) with
  | param :: _, _ ->
      not_implemented st param "generic types are";
      scope
  | [], None ->
      report_at st (span decl) Modules.abstract_type_in_module;
      scope
  | [], Some ty ->
      let scope =
        bind st scope (Type_def.name decl) ~kind:Type
          ~attributes:(Type_def.attributes decl)
      in
      type_ st scope ty

(* A declaration that is not a variable or a type declares nothing that is known
   here. *)
let local_declaration st scope = function
  | Decl_var decl -> local_variables st scope decl
  | Decl_type decl -> local_type st scope decl
  | Decl_static_assert decl ->
      not_implemented st decl "`static_assert` is";
      scope
  | Decl_macro decl ->
      not_implemented st decl "macros that expand to declarations are";
      scope
  | Decl_fn _ | Decl_module _ | Decl_module_type _ | Decl_using _ | Decl_attr _
  | Decl_error _ ->
      scope

(* The scope a header's condition and the statements under it are in. *)
let header st scope h =
  let scope =
    Cond_header.declaration h
    |> Option.fold ~none:(enter scope)
         ~some:(local_declaration st (enter scope))
  in
  expr_opt st scope (Cond_header.condition h);
  scope

let header_opt st scope h =
  Option.fold ~none:(enter scope) ~some:(header st scope) h

(* The scope after a statement, which only a declaration changes. *)
let rec stmt st scope s =
  match s with
  | Stmt_decl decl -> local_declaration st scope decl
  | Stmt_block _ | Stmt_return _ | Stmt_expr _ | Stmt_assign _ | Stmt_empty _
  | Stmt_if _ | Stmt_switch _ | Stmt_while _ | Stmt_do _ | Stmt_for _
  | Stmt_loop _ | Stmt_break _ | Stmt_continue _ | Stmt_defer _ | Stmt_labeled _
  | Stmt_error _ ->
      closed_stmt st scope s;
      scope

(* A statement whose declarations are not seen after it. *)
and closed_stmt st scope = function
  | Stmt_decl decl -> ignore (local_declaration st (enter scope) decl)
  | Stmt_block b -> stmts st (enter scope) (Block.stmts b)
  | Stmt_return s -> expr_opt st scope (Return_stmt.value s)
  | Stmt_expr s -> expr_opt st scope (Expr_stmt.expr s)
  | Stmt_assign s -> assignment st scope s
  | Stmt_if s ->
      let scope = header_opt st scope (If_stmt.header s) in
      Option.iter (closed_stmt st scope) (If_stmt.then_ s);
      Option.iter (closed_stmt st scope) (If_stmt.else_ s)
  | Stmt_while s ->
      let scope = header_opt st scope (While_stmt.header s) in
      Option.iter (closed_stmt st scope) (While_stmt.body s)
  | Stmt_do s ->
      Option.iter (closed_stmt st scope) (Do_stmt.body s);
      ignore (header_opt st scope (Do_stmt.header s))
  | Stmt_for s -> for_ st scope s
  | Stmt_loop s ->
      Option.iter
        (fun b -> stmts st (enter scope) (Block.stmts b))
        (Loop_stmt.body s)
  | Stmt_switch s ->
      let scope = header_opt st scope (Switch_stmt.header s) in
      Switch_stmt.clauses s |> List.fold ~init:scope (case_clause st) |> ignore
  | Stmt_labeled s -> Option.iter (closed_stmt st scope) (Labeled_stmt.body s)
  | Stmt_defer s ->
      Option.iter (closed_stmt st (enter scope)) (Defer_stmt.body s)
  (* [Check] finds what a label names, which is not an ordinary name. *)
  | Stmt_break _ | Stmt_continue _ -> ()
  | Stmt_empty _ | Stmt_error _ -> ()

and assignment st scope s =
  expr_opt st scope (Assign_stmt.target s);
  expr_opt st scope (Assign_stmt.value s)

and for_ st scope s =
  let scope = enter scope in
  let scope =
    match For_stmt.init s with
    | Some (For_declaration decl) -> local_declaration st scope decl
    | Some (For_items items) ->
        List.iter (for_item st scope) items;
        scope
    | Some For_nothing | None -> scope
  in
  expr_opt st scope (For_stmt.condition s);
  List.iter (for_item st scope) (For_stmt.step s);
  Option.iter (closed_stmt st scope) (For_stmt.body s)

and for_item st scope = function
  | Item_expr e -> expr st scope e
  | Item_assign s -> assignment st scope s

(* The scope of the clauses after this one. In C they see what this one
   declares, so a use of it there is reported: it must not mean something else.

     int x = 1;
     switch (n) {
         case 0:
             int x = 2;
             break;
         default:
             return x;      C has the inner `x` here, with no value yet
     }

   So the `x` of the first clause goes to [other_cases], and [path] reports a
   use of such a name instead of looking further out. A clause that declares its
   own `x` takes it off again.

   What a label binds, as the `r` in `case .circle(r):`, is in the same block as
   the body. It does not go to [other_cases]: C has no such labels, so there is
   nothing that it would mean there. Whether it can be bound is for [Check] to
   say. *)
and case_clause st scope clause =
  let label inner node =
    match Case_label.label node with
    | Some (Label_value e) ->
        expr st scope e;
        inner
    | Some (Label_pattern pattern) -> (
        match Case_pattern.binding pattern with
        | Some (Copy token | Pointer_to token) ->
            bind st inner (Some token) ~kind:Variable ~attributes:[]
        | None -> inner)
    | Some Label_default | None -> inner
  in
  let bound =
    Case_clause.labels clause |> List.fold ~init:(enter scope) label
  in
  let after = Case_clause.body clause |> List.fold ~init:bound (stmt st) in
  let declared =
    Names.filter (fun name _ -> not (Names.mem name bound.block)) after.block
  in
  let other_cases =
    Names.union (fun _ span _ -> Some span) declared scope.other_cases
  in
  { scope with other_cases }

and stmts st scope list = ignore (List.fold ~init:scope (stmt st) list)

(* One expression at the top level *)

let in_initializer ~loaded module_ origin e =
  let st = start ~loaded module_ origin ~next_index:0 in
  expr st outside_functions e;
  finish st

(* Declarations *)

let param st scope p =
  bind st scope (Param.name p) ~kind:Variable ~attributes:(Param.attributes p)

(* The parameters are in the same block as the body, as in C23. *)
let function_ st decl =
  let scope =
    Fn_decl.params decl |> List.fold ~init:outside_functions (param st)
  in
  Option.iter
    (fun body -> stmts st scope (Block.stmts body))
    (Fn_decl.body decl)

(* A state that resolves as [st] does, but drops what it would report. *)
let unreported st = { st with diagnostics = Diagnostics.create () }

(* The initializer of a `T[*]`. The index of the first designator of each item
   is what the length is counted from. *)
let counted_initializer st = function
  | Expr_braced braced ->
      Expr_braced.items braced
      |> List.iter (fun item ->
          (match Init_item.designators item with
          | first :: rest ->
              designator (unreported st) outside_functions first;
              List.iter (designator st outside_functions) rest
          | [] -> ());
          Option.iter (expr st outside_functions) (Init_item.value item))
  | e -> expr st outside_functions e

(* [Interface] resolves what it evaluates with [in_initializer], and reports
   what is wrong in it: the initializer of a constant, and the indices that the
   length of a `T[*]` is counted from.

     constexpr int L = MISSING + 1;           `MISSING` is reported by Interface
     int[*] xs = { [MISSING] = 1, 2 };        so is this one

   It has to, as a `.clmi` does not come here. Here they are resolved again, for
   the uses that the language server looks up, and [unreported] keeps them from
   being reported twice. *)
let module_variables st decl =
  let initializer_ =
    if Var_decl.is_constexpr decl then expr (unreported st) outside_functions
    else
      match Option.bind (Var_decl.ty decl) Type.structure with
      | Some (Ty_array { length = Length_inferred; _ }) ->
          counted_initializer st
      | Some _ | None -> expr st outside_functions
  in
  Var_decl.variables decl
  |> List.iter (fun v -> Option.iter initializer_ (Variable.initializer_ v))

(* [Modules] has reported what it does not handle. *)
let declaration st = function
  | Decl_fn decl when List.is_empty (Fn_decl.type_params decl) ->
      function_ st decl
  | Decl_var decl -> module_variables st decl
  | Decl_fn _ | Decl_type _ | Decl_static_assert _ | Decl_macro _ | Decl_attr _
  | Decl_module _ | Decl_module_type _ | Decl_using _ | Decl_error _ ->
      ()

let body st ({ names; decls; owner = _ } : Modules.body) =
  List.iter (declaration { st with module_ = names }) decls

let functors st decls =
  Modules.written_functors decls st.module_
  |> List.iter (fun functor_ ->
      Modules.bodies_of_functor functor_ st.module_ |> List.iter (body st))

let start_in_file ~loaded module_ origin =
  start ~loaded module_ origin ~next_index:(Modules.next_index module_)

let run ~loaded module_ file =
  let st = start_in_file ~loaded module_ Implementation in
  let decls = File.decls file in
  Modules.bodies_of_file decls module_ |> List.iter (body st);
  functors st decls;
  finish st

let constexpr_functions ~loaded module_ origin file =
  let st = start_in_file ~loaded module_ origin in
  Modules.bodies_of_file (File.decls file) module_
  |> List.iter (fun ({ names; decls; owner = _ } : Modules.body) ->
      decls
      |> List.iter (function
        | Decl_fn decl as function_ when Fn_decl.is_constexpr decl ->
            declaration { st with module_ = names } function_
        | Decl_fn _ | Decl_type _ | Decl_var _ | Decl_static_assert _
        | Decl_macro _ | Decl_attr _ | Decl_module _ | Decl_module_type _
        | Decl_using _ | Decl_error _ ->
            ()));
  finish st

let functors ~loaded module_ file ~after =
  let st =
    {
      module_;
      loaded;
      resolved = { after with next_index = after.next_index };
      diagnostics = Diagnostics.create ();
    }
  in
  functors st (File.decls file);
  finish st

let definition (token : Token.t) t =
  Source.Offset.Map.find_opt token.span.start t.definitions

let names (t : t) =
  let deprecated symbol = Symbol.Map.find_opt symbol t.deprecated in
  let name : noted -> Named.name = function
    | Declares (span, symbol) ->
        {
          span;
          referent = Symbol symbol;
          site = Declares_here In_function;
          bound_in = None;
          deprecated = deprecated symbol;
        }
    | Uses (span, symbol) ->
        {
          span;
          referent = Symbol symbol;
          site = Uses_here;
          bound_in = None;
          deprecated = deprecated symbol;
        }
  in
  List.fold_left
    (fun names path -> Named.add_path path names)
    (List.map name t.noted) t.paths

let use p t =
  Option.bind (span p) (fun (span : Span.t) ->
      Source.Offset.Map.find_opt span.start t.uses)

let pp ppf t =
  let entries what symbols =
    Source.Offset.Map.bindings symbols
    |> List.map (fun (offset, symbol) -> (offset, what, symbol))
  in
  entries "defines" t.definitions @ entries "uses" t.uses
  |> List.sort (fun (a, _, _) (b, _, _) -> Source.Offset.compare a b)
  |> List.iter (fun (offset, what, symbol) ->
      Format.fprintf ppf "%a %s %s:%a@." Source.Offset.pp offset what
        (Symbol.Module_id.name (Symbol.module_id symbol))
        Symbol.pp symbol)
