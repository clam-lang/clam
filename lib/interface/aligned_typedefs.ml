module By_type = Map.Make (struct
  type t = Ty.t * Ty.alignment

  let compare = Stdlib.compare
end)

type t = string By_type.t Lazy.t

let is_of_c symbol =
  Symbol.Module_id.equal (Symbol.module_id symbol) Symbol.Module_id.c

(* A typedef without an alignment of its own is left out, which is nearly every
   one. *)
let among types =
  let add symbol ({ ty; alignment; _ } : Ty.slot) found =
    match alignment with
    | (Less _ | More _) when is_of_c symbol ->
        By_type.add (ty, alignment) (Symbol.name symbol) found
    | Own | Less _ | More _ -> found
  in
  lazy (Symbol.Map.fold add types By_type.empty)

let find t ({ ty; alignment; _ } : Ty.slot) =
  By_type.find_opt (ty, alignment) (Lazy.force t)
