(* ERROR: match *)
let f ~x:(y : 'a. 'a -> 'a) () = y
(* ERROR: match *)
let g ~x:(y : 'b. 'b -> 'b) () = y
let h ~x:(y : 'a. 'a -> 'b) () = y
let k ~x:(y : int -> int) () = y
