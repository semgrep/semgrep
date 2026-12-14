let result =
  let module Local = struct
    (* ERROR: match *)
    let value = prepare 7
  end in
  Local.value

let other =
  let module Local = struct
    let value = prepare_other 7
  end in
  Local.value
