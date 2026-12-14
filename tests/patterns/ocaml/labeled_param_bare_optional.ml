(* ERROR: match *)
let f ?x () = x
(* ERROR: match *)
let g ?(x) () = x
(* ERROR: match *)
let h ?(x = 1) () = x
(* ERROR: match *)
let k ?x:(x = 1) () = x
let m ~x () = x
let n x () = x
