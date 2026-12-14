(* ERROR: match *)
let f (x : 'a -> 'a) = x
(* ERROR: match *)
let g (x : 'b -> 'b) = x
let h (x : 'a -> 'b) = x
let k (x : int -> int) = x
