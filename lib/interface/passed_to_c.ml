module Diagnostic = Source.Diagnostic

type use = By_value | Variable

type t = {
  at : Source.Span.t;
  ty : Ty.t;
  use : use;
  incomplete : Ty.t -> (Source.Span.t -> Diagnostic.t) option;
  passed_by : string option;
}

let abstract_types structs declared =
  declared
  |> List.concat_map (fun (declaration, ty) ->
      Ty.passed_in structs ty
      |> List.filter_map Ty.abstract
      |> List.map (fun abstract -> (abstract, declaration)))
  |> List.fold ~init:Symbol.Map.empty (fun found (abstract, declaration) ->
      Symbol.Map.update abstract
        (fun first -> Some (Option.value first ~default:declaration))
        found)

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
let unpassable structs ~incomplete :
    Ty.t -> (Source.Span.t -> Diagnostic.t) option = function
  | Void -> None
  | Array _ as ty -> Some (array ty)
  | ty when Ty.has_size_zero structs ty ->
      Some (Size_errors.zero_passed_to_c Ty.pp ty)
  | ( Integer _ | Floating _ | Bool | Pointer _ | Optional _ | Nullptr
    | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
    | Slice _ | Error ) as ty ->
      incomplete ty

let in_function_type ty (found : Diagnostic.t) =
  let label =
    Format.asprintf "a function type in this takes or returns `%a`" Ty.pp ty
  in
  { found with label = Some label }

let with_reason passed_by (error : Diagnostic.t) =
  let reason = Option.map (fun text -> Diagnostic.Note text) passed_by in
  { error with notes = Option.to_list reason @ error.notes }

let check structs declared =
  let check { at; ty; use; incomplete; passed_by } =
    let unpassable ty =
      unpassable structs ~incomplete ty
      |> Option.map (fun error -> error at |> with_reason passed_by)
    in
    let itself =
      match use with By_value -> unpassable ty | Variable -> None
    in
    match itself with
    | Some _ -> itself
    | None ->
        Ty.passed_in structs ty
        |> List.find_map (fun ty ->
            unpassable ty |> Option.map (in_function_type ty))
  in
  List.filter_map check declared
