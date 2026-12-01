let f a =
  (* ERROR: *)
  match a with [1; 9] -> true

let g a =
  (* ERROR: *)
  match a with [1; 5; 9] -> true

let h a =
  (* ERROR: *)
  match a with [1; 5; 7; 9] -> true

let i a =
  (* Wrong last element: no match. *)
  match a with [1; 5; 8] -> true

let j a =
  (* Wrong first element: no match. *)
  match a with [2; 9] -> true
