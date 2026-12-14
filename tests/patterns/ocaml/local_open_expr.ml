let direct () =
  (* ERROR: match *)
  M.(f 1)

let via_let_open () =
  (* ERROR: match *)
  let open M in
  f 1

let other_module () = N.(f 1)
