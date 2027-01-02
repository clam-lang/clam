type t = { parameters : bool list; result : bool }

let after prefix text =
  if String.starts_with ~prefix text then
    Some (String.drop (String.length prefix) text)
  else None

(* `[[gnu::nonnull]]` is `__attribute__((nonnull))`. *)
let without_gnu attribute =
  after "gnu::" attribute |> Option.value ~default:attribute

(* What the attribute `nonnull` of a function says must not be null. *)
type marked = Every_pointer | Numbered of int list  (** from 1 *)

(* The attribute as clang writes it:

     nonnull))           Every_pointer
     nonnull(1, 3)))     Numbered [1; 3]
     gnu::nonnull]]      Every_pointer *)
let nonnull_of attribute =
  match after "nonnull" (without_gnu attribute) with
  | None -> None
  | Some rest
    when List.exists
           (fun prefix -> String.starts_with ~prefix rest)
           [ "))"; "]]" ] ->
      Some Every_pointer
  | Some rest -> (
      match (after "(" rest, String.index_opt rest ')') with
      | Some _, Some stop ->
          String.slice ~start:1 ~stop rest
          |> String.split_on_char ','
          |> List.map (fun number -> int_of_string (String.trim number))
          |> fun numbers -> Some (Numbered numbers)
      | _, _ -> None)

let nonnull_in head =
  Header_attributes.in_head head |> List.filter_map nonnull_of

(* `int a[static 2]`. Clang does not write what is in the brackets of a parameter
   of a parameter, as in `int ( *f)(int a[static 2])`. *)
let is_array_with_static parameter =
  match String.index_opt parameter '[' with
  | None -> false
  | Some from ->
      List.exists
        (fun part -> Option.is_some (String.find ~from part parameter))
        [ "[static "; " static " ]

(* Clang takes any `nonnull` on a parameter to be about the parameter, also one
   with a number that is about a function: `int ( *f)(int * )
   __attribute__((nonnull(1)))`. *)
let is_marked_itself parameter =
  is_array_with_static parameter || not (List.is_empty (nonnull_in parameter))

let rec drop_first mark = function
  | [] -> []
  | first :: rest when first = mark -> rest
  | first :: rest -> first :: drop_first mark rest

(* The [head] has the attributes of the parameters in it too, and those are about
   something else:

     __attribute__((nonnull)) int f(int *a, int *b)       both
     int g(int *a __attribute__((nonnull)), int *b)       only `a` *)
let on_function head ~parameters =
  List.concat_map nonnull_in parameters
  |> List.fold ~init:(nonnull_in head) (Fun.flip drop_first)

let marks_in head function_ =
  let parameters = Clang.parameter_heads function_ in
  let marked = on_function head ~parameters in
  let is_marked_by_function number = function
    | Every_pointer -> true
    | Numbered numbers -> List.exists (Int.equal number) numbers
  in
  List.mapi
    (fun index parameter ->
      is_marked_itself parameter
      || List.exists (is_marked_by_function (index + 1)) marked)
    parameters

let is_result_in head =
  Header_attributes.in_head head
  |> List.exists (fun attribute ->
      Option.is_some (after "returns_nonnull" (without_gnu attribute)))

(* Most functions have no mark, and to have clang write each parameter takes
   time. *)
let of_function function_ =
  let head = Clang.head function_ in
  let has part = Option.is_some (String.find ~from:0 part head) in
  let parameters =
    if has "nonnull" || (has "[" && has "static ") then marks_in head function_
    else List.map (fun _ -> false) (Clang.parameters function_)
  in
  { parameters; result = has "returns_nonnull" && is_result_in head }
