(* ERROR: match *)
external single : int -> int = "caml_foo"
(* ERROR: match *)
external dual : int -> int = "caml_foo" "caml_foo_native"
external other : int -> int = "caml_other" "caml_other_native"
