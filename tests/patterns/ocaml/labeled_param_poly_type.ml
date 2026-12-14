(* ERROR: match *)
let f ~x:(y : 'a. 'a -> 'a) () = y
let g ~x:(y : 'b. 'b -> 'b) () = y
let h ~x:(y : int -> int) () = y
