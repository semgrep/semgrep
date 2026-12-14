(* ERROR: match *)
let choose ?(callback : 'a. 'a -> 'a = default_factory 7) () = callback 0
let other ?(callback : 'a. 'a -> 'a = different_factory 7) () = callback 0
