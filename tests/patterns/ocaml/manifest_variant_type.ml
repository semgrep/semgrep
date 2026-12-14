(* ERROR: match *)
type variant = M.variant = private A of int | B
(* ERROR: match *)
type plain = A of int | B
type different = M.variant = A of string | B
