module Diagnostic = Source.Diagnostic
module Body_id = Symbol.Body_id
module Module_id = Symbol.Module_id

type use = By_value | Variable

type t = {
  at : Source.Span.t;
  ty : Ty.t;
  use : use;
  incomplete : Ty.t -> (Source.Span.t -> Diagnostic.t) option;
  passed_by : string option;
}

(* What a type is written with. The members of a struct are not among them. *)
let parts : Ty.t -> Ty.t list = function
  | Pointer { pointee = ty; _ }
  | Slice { element = ty; _ }
  | Optional ty
  | Array { element = ty; _ } ->
      [ ty ]
  | Function { params; result; _ } -> result :: Iarray.to_list params
  | Struct _ | Union _ | Enum_union _ | Integer _ | Floating _ | Bool | Void
  | Nullptr | Enum _ | Abstract _ | Error ->
      []

(* The types that the function types in [ty] take or return by value, but not
   those in the members of a struct. *)
let rec by_value (ty : Ty.t) =
  let inside = List.concat_map by_value (parts ty) in
  match ty with
  | Function _ -> parts ty @ inside
  | Pointer _ | Slice _ | Optional _ | Array _ | Struct _ | Union _
  | Enum_union _ | Integer _ | Floating _ | Bool | Void | Nullptr | Enum _
  | Abstract _ | Error ->
      inside

type member = { struct_ : Ty.t; struct_id : Body_id.t; member : Ty.member }

(* Adds each member that C can get to from [ty] to [found], in reverse. [seen] is
   the structs whose members have been added, so that this is done once in a
   file. *)
let rec add_members structs (seen, found) (ty : Ty.t) =
  match ty with
  | (Struct id | Union id | Enum_union id)
    when not
           (Body_id.Set.mem id seen
           || Module_id.equal (Body_id.module_id id) Module_id.c) ->
      Iarray.fold_left
        (fun (seen, found) (member : Ty.member) ->
          add_members structs
            (seen, { struct_ = ty; struct_id = id; member } :: found)
            member.slot.ty)
        (Body_id.Set.add id seen, found)
        (Ty.all_members structs id)
  | Struct _ | Union _ | Enum_union _ | Pointer _ | Slice _ | Optional _
  | Array _ | Function _ | Integer _ | Floating _ | Bool | Void | Nullptr
  | Enum _ | Abstract _ | Error ->
      List.fold ~init:(seen, found) (add_members structs) (parts ty)

let abstract_types structs declared =
  let add (seen, found) (declaration, ty) =
    let seen, members = add_members structs (seen, []) ty in
    let found =
      ty :: List.rev_map (fun { member; _ } -> member.slot.ty) members
      |> List.concat_map by_value
      |> List.filter_map Ty.abstract
      |> List.fold ~init:found (fun found abstract ->
          Symbol.Map.update abstract
            (fun first -> Some (Option.value first ~default:declaration))
            found)
    in
    (seen, found)
  in
  let _, found =
    List.fold ~init:(Body_id.Set.empty, Symbol.Map.empty) add declared
  in
  found

let array ty span =
  Diagnostic.error span
    ~label:(Format.asprintf "has type `%a`" Ty.pp ty)
    ~notes:
      [
        Note
          (Format.asprintf
             "C turns an array parameter into a pointer to its first element, \
              but `%a` in Clam is the whole array, passed by value"
             Ty.pp ty);
        Help (Format.asprintf "use a pointer: `%a*`" Ty.pp ty);
      ]
    "C cannot take or return an array by value"

(* What is wrong with a [ty] that C takes or returns by value. *)
let unpassable ~has_size_zero ~incomplete :
    Ty.t -> (Source.Span.t -> Diagnostic.t) option = function
  | Void -> None
  | Array _ as ty -> Some (array ty)
  | ty when has_size_zero ty -> Some (Size_errors.zero_passed_to_c Ty.pp ty)
  | ( Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
    | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
    | Slice _ | Error ) as ty ->
      incomplete ty

(* [ty] with a pointer for each [unpassable] type that a function type in it takes
   or returns, also for one in another function type:

     void(void(int[4], int)*, int)*     void(void(int[4]*, int)*, int)*

   The members of a struct in [ty] stay as they are. *)
let rec with_pointers ~unpassable ty =
  let passed ty =
    let with_pointers = with_pointers ~unpassable ty in
    match unpassable ty with
    | None -> with_pointers
    | Some _ -> Ty.pointer_to (Ty.mutable_ with_pointers)
  in
  let whole : Ty.t -> Ty.slot option = function
    | Function ({ params; result; _ } as signature) ->
        let params = Iarray.map passed params and result = passed result in
        Some (Ty.mutable_ (Function { signature with params; result }))
    | Pointer _ | Slice _ | Optional _ | Array _ | Struct _ | Union _
    | Enum_union _ | Integer _ | Floating _ | Bool | Void | Nullptr | Enum _
    | Abstract _ | Error ->
        None
  in
  let abstract symbol = Ty.mutable_ (Abstract symbol) in
  let ({ ty; _ } : Ty.slot) =
    Ty.substitute { whole; abstract; body = Fun.id } (Ty.mutable_ ty)
  in
  ty

(* [error] about a type that a function type takes or returns, for the type
   [written] that has it. *)
let in_function_type (error : Diagnostic.t) ~label ~help =
  let is_note = function Diagnostic.Note _ -> true | Help _ -> false in
  {
    error with
    label = Some label;
    notes = List.filter is_note error.notes @ Option.to_list help;
  }

let use_pointers ~unpassable ty =
  Diagnostic.Help
    (Format.asprintf "use a pointer: `%a`" Ty.pp (with_pointers ~unpassable ty))

(* Whether [id] is written in the file of [module_id], and not in another one or
   in a functor whose application makes it. *)
let is_written_in module_id id =
  Module_id.equal (Body_id.module_id id) module_id
  &&
  match Body_id.owner id with
  | Application _ -> false
  | In_file _ | Module _ | Module_type | Parameter _ | Functor _ -> true

(* A member that is written somewhere else has its types with their modules, and
   no help, as this file cannot change it. *)
let in_member ~module_id ~unpassable { struct_; struct_id; member } error =
  let is_here = is_written_in module_id struct_id in
  let pp ppf ty =
    if is_here then Ty.pp ppf ty else Ty.pp_qualified ppf (Ty.mutable_ ty)
  in
  let ty = member.slot.ty in
  let name =
    match member.name with
    | Some name -> name
    | None -> failwith "a member with a function type and no name"
  in
  let label =
    Format.asprintf "leads to the member `%s` of `%a`, whose type is `%a`" name
      pp struct_ pp ty
  in
  in_function_type error ~label
    ~help:(if is_here then Some (use_pointers ~unpassable ty) else None)

let with_reason passed_by (error : Diagnostic.t) =
  let reason = Option.map (fun text -> Diagnostic.Note text) passed_by in
  { error with notes = Option.to_list reason @ error.notes }

let check structs ~module_id declared =
  let has_size_zero =
    Value_facts.has_size_zero (fun id -> Body_id.Map.find_opt id structs)
  in
  let check seen { at; ty; use; incomplete; passed_by } =
    let unpassable = unpassable ~has_size_zero ~incomplete in
    let first_by_value ty =
      by_value ty
      |> List.find_map (fun ty ->
          unpassable ty |> Option.map (fun error -> (ty, error at)))
    in
    let itself =
      match use with
      | By_value -> unpassable ty |> Option.map (fun error -> error at)
      | Variable -> None
    in
    let in_ty =
      first_by_value ty
      |> Option.map (fun (passed, error) ->
          in_function_type error
            ~label:
              (Format.asprintf "a function type in this takes or returns `%a`"
                 Ty.pp passed)
            ~help:(Some (use_pointers ~unpassable ty)))
    in
    let seen, members = add_members structs (seen, []) ty in
    let in_members =
      List.rev members
      |> List.filter_map (fun ({ member; _ } as reached) ->
          first_by_value member.slot.ty
          |> Option.map (fun (_, error) ->
              in_member ~module_id ~unpassable reached error))
    in
    ( seen,
      Option.to_list itself @ Option.to_list in_ty @ in_members
      |> List.map (with_reason passed_by) )
  in
  let _, errors = List.fold_left_map check Body_id.Set.empty declared in
  List.concat errors
