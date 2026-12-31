module type Key = sig
  type t

  val compare : t -> t -> int
end

module Make (Key : Key) = struct
  module Keys = Set.Make (Key)

  (* [path] has the same names as [keys], the last one first. *)
  type t = { keys : Keys.t; path : Key.t list }

  let none = { keys = Keys.empty; path = [] }

  (* The names after [key] in [path], in the order in which they were followed, and
     then those in [later]. *)
  let rec after key later = function
    | last :: _ when Key.compare last key = 0 -> later
    | last :: before -> after key (last :: later) before
    | [] -> failwith "a name that was followed and is not on the path"

  let add { keys; path } key =
    if Keys.mem key keys then Error (after key [] path)
    else Ok { keys = Keys.add key keys; path = key :: path }
end
