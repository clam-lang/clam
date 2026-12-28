let definitions ({ int64; wchar; _ } : Target.t) : (string * Integer.t) list =
  [
    ("size_t", Integer.size);
    ("ptrdiff_t", Ranked (Long, Signed));
    ("intptr_t", Ranked (Long, Signed));
    ("uintptr_t", Ranked (Long, Unsigned));
    ("int8_t", Ranked (Char, Signed));
    ("int16_t", Ranked (Short, Signed));
    ("int32_t", Ranked (Int, Signed));
    ("int64_t", Ranked (int64, Signed));
    ("uint8_t", Ranked (Char, Unsigned));
    ("uint16_t", Ranked (Short, Unsigned));
    ("uint32_t", Ranked (Int, Unsigned));
    ("uint64_t", Ranked (int64, Unsigned));
    ("char8_t", Ranked (Char, Unsigned));
    ("char16_t", Ranked (Short, Unsigned));
    ("char32_t", Ranked (Int, Unsigned));
    ("wchar_t", wchar);
  ]

let id = Symbol.Module_id.built_in "<prelude>"

let types target =
  definitions target
  |> List.mapi (fun index (name, ty) -> (Symbol.make id ~index name, ty))

(* The names and their order are the same on every target, so that the symbols
   are too. *)
let symbols =
  types Target.host
  |> List.map (fun (symbol, _) -> (Symbol.name symbol, symbol))
  |> List.to_seq |> String.Map.of_seq

let find name = String.Map.find_opt name symbols
