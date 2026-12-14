let positional (f : 'a. 'a -> 'a) = f 0
let required ~callback:(f : 'a 'b. 'a -> 'b -> 'a) = f 0 false
let optional ?(f : 'a. 'a -> 'a = identity) () = f 0
let named_default ?callback:(f : 'a. 'a -> 'a = identity) () = f 0
type higher_rank = ('a. 'a -> 'a) -> int
