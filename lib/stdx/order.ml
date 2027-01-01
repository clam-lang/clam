let rec lexicographic = function
  | [] -> 0
  | compare_part :: rest -> (
      match compare_part () with 0 -> lexicographic rest | order -> order)
