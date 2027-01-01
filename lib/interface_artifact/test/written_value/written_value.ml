let equal a b =
  let written value = Marshal.to_string value [ Marshal.No_sharing ] in
  String.equal (written a) (written b)
