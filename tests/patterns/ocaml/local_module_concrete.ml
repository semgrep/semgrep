let positive () =
  (* ERROR: match *)
  let module Local = Impl in
  Local.run 1

let negative () =
  let module Local = Other in
  Local.run 1
