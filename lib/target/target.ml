type t = { char : Integer.sign; int64 : Integer.rank; wchar : Integer.t }

let int_wchar : Integer.t = Ranked (Int, Signed)
let unsigned_wchar : Integer.t = Ranked (Int, Unsigned)

let host =
  match (Build_machine.system, Build_machine.architecture) with
  | "macosx", _ -> { char = Signed; int64 = Long_long; wchar = int_wchar }
  | "linux", "amd64" -> { char = Signed; int64 = Long; wchar = int_wchar }
  | "linux", "arm64" ->
      { char = Unsigned; int64 = Long; wchar = unsigned_wchar }
  | system, architecture ->
      Format.ksprintf failwith "no target for %s on %s" system architecture
