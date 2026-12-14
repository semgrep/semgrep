(* ERROR: match *)
let f ~x () = x
(* ERROR: match *)
let g ~(x) () = x
(* ERROR: match *)
let h ~x:x () = x
(* ERROR: match *)
let k ~(x : int) () = x
let m ?x () = x
let n x () = x
