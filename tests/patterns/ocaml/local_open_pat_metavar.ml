let inspect = function
  (* ERROR: match *)
  | M.(A x) -> x
  | M.(x) -> x
  | N.(B y) -> y
  | z -> z
