open Core

module Globals = Map.Make (struct
  type t = global

  let compare = Core_type.compare_globals
end)

let weaker_parameter a b =
  let a = Core_type.drop_outer_restrict a
  and b = Core_type.drop_outer_restrict b in
  if Core_type.is_subtype a b then b else a

let join (a : signature) (b : signature) =
  { a with params = Iarray.map2 weaker_parameter a.params b.params }

let add_signature known = function
  | Import_variable _ -> known
  | Import_function (global, signature) ->
      let add = function
        | None -> Some signature
        | Some joined when Core_type.signatures_compatible joined signature ->
            Some (join joined signature)
        | Some _ as joined -> joined
      in
      Globals.update global add known

let once imports =
  let joined = List.fold ~init:Globals.empty add_signature imports in
  let add (left, declared) import =
    match import with
    | Import_variable _ -> (left, import :: declared)
    | Import_function (global, signature) -> (
        match Globals.find_opt global joined with
        | Some joined when Core_type.signatures_compatible joined signature ->
            if Globals.mem global left then
              ( Globals.remove global left,
                Import_function (global, joined) :: declared )
            else (left, declared)
        | Some _ | None -> (left, import :: declared))
  in
  let _, declared = List.fold ~init:(joined, []) add imports in
  List.rev declared
