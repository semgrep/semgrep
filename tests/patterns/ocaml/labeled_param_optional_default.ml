(* ERROR: match *)
let f ?(x = 1) () = x
let g ?(x = 2) () = x
(* ERROR: match *)
let h ?x:(x = 1) () = x
let k ~(x : int) () = x
